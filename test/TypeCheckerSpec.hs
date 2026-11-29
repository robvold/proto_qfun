module Main (main) where

import AST
import Data.List (isInfixOf)
import Parser (parseProtoQfun)
import System.Directory (listDirectory)
import System.FilePath ((</>), takeExtension)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import TypeCheck.Error (TypeError (..))
import TypeChecker (typeCheck)
import qualified TypedAST as TypedAST

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "TypeChecker"
    [ testGroup
        "Recursive Definitions"
        [ testCase "recursive definition is rejected" $
            case typeCheck mutualRecursiveProgram of
              Left (RecursiveDefinitionError ["f", "g", "f"]) -> pure ()
              Left err -> assertFailure ("expected RecursiveDefinitionError f, g, f, got: " ++ show err)
              Right _ -> assertFailure "expected recursive definition error"
        , testCase "use calls idQ" $
            case typeCheck forwardCallProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        ],
      testGroup
        "Patterns"
        [ testCase "TVec list sugar [q0, q1, q2] binds against Qubit[3]" $
            case typeCheck vec3ListSugarProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "TVec [] binds against Qubit[0]" $
            case typeCheck vec0NilProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "TVec list sugar wrong length is rejected" $
            case typeCheck vec3WrongLengthProgram of
              Left (InvalidPatternError msg) ->
                assertBool ("unexpected message: " ++ msg) ("wrong length" `isInfixOf` msg || "cons pattern" `isInfixOf` msg)
              Left err -> assertFailure ("expected InvalidPatternError, got: " ++ show err)
              Right _ -> assertFailure "expected type error for wrong-length list pattern"
        ]
    , testGroup
        "Checking"
        [ testCase "qinit 2 elaborates as PQinit" $
            case typeCheck qinit2Program of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right prog ->
                case soleClauseRhs prog of
                  TypedAST.ELeftExpr (TypedAST.PQinit 2) ->
                    pure ()
                  other ->
                    assertFailure ("expected qinit 2, got: " ++ show other)
        , testCase "qinit 2 is rejected at Qubit[3]" $
            case typeCheck qinit2WrongSizeProgram of
              Left (TypeMismatchError _ _) -> pure ()
              Left err -> assertFailure ("expected TypeMismatchError, got: " ++ show err)
              Right _ -> assertFailure "expected qinit 2 to be rejected at Qubit[3]"
        , testCase "let cons onto a vector tail synthesizes Qubit[4]" $
            case typeCheck consTailLetProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "TVec RHS wrong length is rejected" $
            case typeCheck vec3RhsWrongLengthProgram of
              Left (FunctionArgumentTypeError msg) ->
                assertBool ("unexpected message: " ++ msg) ("wrong length" `isInfixOf` msg)
              Left err -> assertFailure ("expected FunctionArgumentTypeError, got: " ++ show err)
              Right _ -> assertFailure "expected type error for wrong-length list RHS"
        , testCase "empty case is rejected" $
            case typeCheck emptyCaseProgram of
              Left EmptyCaseError -> pure ()
              Left err -> assertFailure ("expected EmptyCaseError, got: " ++ show err)
              Right _ -> assertFailure "expected empty case error"
        ]
    , testGroup
        "Declaration names"
        [ testCase "decl named Z is rejected" $
            case typeCheck declNamedZProgram of
              Left (ReservedNameError "Z") -> pure ()
              Left err -> assertFailure ("expected ReservedNameError Z, got: " ++ show err)
              Right _ -> assertFailure "expected reserved builtin name error"
        , testCase "duplicate declaration is rejected" $
            case typeCheck duplicateDeclProgram of
              Left (DuplicateIdentifierError msg) ->
                assertBool ("unexpected message: " ++ msg) ("duplicate declaration" `isInfixOf` msg)
              Left err -> assertFailure ("expected DuplicateIdentifierError, got: " ++ show err)
              Right _ -> assertFailure "expected duplicate declaration error"
        ]
    , testGroup
        "Linearity"
        [ testCase "single use of param is ok" $
            case typeCheck idQubitProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "unused param is rejected" $
            case typeCheck unusedQubitProgram of
              Left (UnusedLinearVariablesError _) -> pure ()
              Left err -> assertFailure ("expected UnusedLinearVariables, got: " ++ show err)
              Right _ -> assertFailure "expected unused linear variable error"
        , testCase "double use of param is rejected" $
            case typeCheck dupQubitProgram of
              Left (MultipleVariableUseError "q") -> pure ()
              Left err -> assertFailure ("expected VariableUsedTwice q, got: " ++ show err)
              Right _ -> assertFailure "expected variable used twice error"
        , testCase "reversible body cannot call qinit" $
            case typeCheck reversibleCallsQinitProgram of
              Left (ReversibleCallError "qinit") -> pure ()
              Left err -> assertFailure ("expected ReversibleCallError qinit, got: " ++ show err)
              Right _ -> assertFailure "expected reversible call error"
        , testCase "non-reversible body may call qinit" $
            case typeCheck qinit2Program of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "-> body with only reversible ops should be <->" $
            case typeCheck shouldBeReversibleProgram of
              Left (ShouldBeReversibleError "waste") -> pure ()
              Left err -> assertFailure ("expected ShouldBeReversibleError waste, got: " ++ show err)
              Right _ -> assertFailure "expected should-be-reversible error"
        , testCase "Bit[2] <-> Bit[2] has matching cardinality" $
            case typeCheck bit2ReversibleOkProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "Bit[2] <-> Bit[3] has mismatched cardinality" $
            case typeCheck bit2ReversibleBadProgram of
              Left (ReversibleCardinalityError _ _) -> pure ()
              Left err -> assertFailure ("expected ReversibleCardinalityError, got: " ++ show err)
              Right _ -> assertFailure "expected reversible cardinality error"
        , testCase "(Qubit, Bit) <-> (Bit, Qubit) has matching cardinality" $
            case typeCheck qubitBitSwapProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "(Qubit, Qubit) <-> Qubit[2] has matching cardinality" $
            case typeCheck qubitPairToVecProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "(Qubit, Bit) <-> Qubit[2] has mismatched cardinality" $
            case typeCheck qubitBitToVecProgram of
              Left (ReversibleCardinalityError _ _) -> pure ()
              Left err -> assertFailure ("expected ReversibleCardinalityError, got: " ++ show err)
              Right _ -> assertFailure "expected reversible cardinality error"
        , testCase "case b of 0 -> 0 and 1 -> b is 0 against 1" $
            case typeCheck caseZeroAgainstOneDecl of
              Left (MultipleVariableUseError _) -> pure ()
              Left err -> assertFailure ("expected MultipleVariableUseError, got: " ++ show err)
              Right _ -> assertFailure "expected MultipleVariableUseError, got success"
        , testCase "const0 = 0 fails linearity check" $
            case typeCheck bitLit0Program of
              Left (UnusedLinearBitsError 0) -> pure ()
              Left err -> assertFailure ("expected UnusedLinearBitsError 0, got: " ++ show err)
              Right _ -> assertFailure "expected UnusedLinearBitsError 0"
        , testCase "let p = case c of 0 -> 0; 1 -> 1 in (0, p) leaves the outer bit owed" $
            case typeCheck letAroundInnerCaseProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "nested case c of 0 -> (0, 0); 1 -> (0, 1) typechecks" $
            case typeCheck nestedBitCaseProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "let around inner case leaves outer variable live until body" $
            case typeCheck letAroundInnerCaseOuterVarProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "bit literals and variables in let binding and let body typecheck" $
            case typeCheck letAndBodyMixedProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        ]
    , testGroup
        "Coverage"
        [ testCase "case 0:bs and 1:bs is exhaustive" $
            case typeCheck bit4FlipFirstProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "two Qubit clauses overlap" $
            case typeCheck twoQubitClausesProgram of
              Left OverlappingArms -> pure ()
              Left err -> assertFailure ("expected OverlappingArms, got: " ++ show err)
              Right _ -> assertFailure "expected overlapping qubit clauses"
        , testCase "case arms that both return 0 overlap" $
            case typeCheck sameBitCaseProgram of
              Left OverlappingArms -> pure ()
              Left err -> assertFailure ("expected OverlappingArms, got: " ++ show err)
              Right _ -> assertFailure "expected overlapping results"
        , testCase "let x = not 1 in x overlaps 0" $
            case typeCheck letNotOverlapsZeroProgram of
              Left OverlappingArms -> pure ()
              Left err -> assertFailure ("expected OverlappingArms, got: " ++ show err)
              Right _ -> assertFailure "expected overlapping results"
        , testCase "not 1 and 0 overlap" $
            case typeCheck notOverlapsZeroProgram of
              Left OverlappingArms -> pure ()
              Left err -> assertFailure ("expected OverlappingArms, got: " ++ show err)
              Right _ -> assertFailure "expected overlapping results"
        , testCase "clause results 1 and 0 are orthogonal" $
            case typeCheck bitNotClausesProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "let x = not 1 in case x of 0 -> x and 1 -> x overlaps 0" $
            case typeCheck letNotCaseOverlapsZeroProgram of
            Left (UnusedLinearBitsError 0) -> pure ()
            Left err -> assertFailure ("expected UnusedLinearBitsError 1, got: " ++ show err)
            Right _ -> assertFailure "expected overlapping results"
        , testCase "let y = case b of 0 -> 0 and 1 -> 0 in y overlaps 0" $
            case typeCheck letCaseOverlapsZeroProgram of
              Left OverlappingArms -> pure ()
              Left err -> assertFailure ("expected OverlappingArms, got: " ++ show err)
              Right _ -> assertFailure "expected overlapping results"
        , testCase "case c of 0 -> (0, b) and 1 -> (0, not b) overlap, b differs per arm" $
            case typeCheck sameNameOverlapProgram of
              Left OverlappingArms -> pure ()
              Left err -> assertFailure ("expected OverlappingArms, got: " ++ show err)
              Right _ -> assertFailure "expected overlapping results, but passed the TypeChecker"
        , testCase "case c of 0 -> (not b, 1) and 1 -> (b, 0) typechecks" $
            case typeCheck caseNotFixedWireProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "case CNOT on Bit[2] keeping x typechecks" $
            case typeCheck bit2CnotKeepXProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "non bijection keeping x does not typecheck" $
            case typeCheck bit2KeepXProgram of
              Left OverlappingArms -> pure ()
              Left err -> assertFailure ("expected OverlappingArms, got: " ++ show err)
              Right _ -> assertFailure "expected overlapping results, but passed the TypeChecker"
        , testCase "case c of 0 -> (not b, 1) and 1 -> (0, b) does not typecheck, condtional swap on scrutunee" $
            case typeCheck caseConditionalSwapProgram of
              Left OverlappingArms -> pure ()
              Left err -> assertFailure ("expected OverlappingArms, got: " ++ show err)
              Right _ -> assertFailure "expected conditional swap error with scrutunee, but got success"
        , testCase "let b' = case c of 0 -> b; 1 -> not b in (c, b') does not typecheck" $ -- Maybe change position of this test to lineariy instead
            case typeCheck bitCnotProgram of
              Left (UnusedLinearBitsError 1) -> pure ()
              Left err -> assertFailure ("expected MultipleVariableUseError c, got: " ++ show err)
              Right _ -> assertFailure ("expected MultipleVariableUseError c, but got success")
        , testCase "non atomically reversible function does not typecheck" $ -- Maybe change position of this test to lineariy instead
            case typeCheck notAtomicallyReversibleProgram of
              Left (UnusedLinearBitsError 1) -> pure ()
              Left err -> assertFailure ("expected UnusedLinearBitsError 1, got: " ++ show err)
              Right _ -> assertFailure "expected UnusedLinearBitsError 1"
        , testCase "f 0:qs = 1:qs and f 1:qs = 0:qs typechecks" $
            case typeCheck bit4MultiClauseProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "case (0, 0), (0, 1), (1, q) is not a full bit table" $
            case typeCheck asymmetricBitCaseProgram of
              Left InexhaustiveArms -> pure ()
              Left err -> assertFailure ("expected InexhaustiveArms, got: " ++ show err)
              Right _ -> assertFailure "expected asymmetric bit case to be rejected"
        ]
    , testCase "example programs typecheck" $
        mapM_ checkExample . filter ((== ".qf") . takeExtension)
          =<< listDirectory "example_programs"
    , testGroup 
        "function modifiers" 
        [ testCase "uncall meas is rejected" $
            case typeCheck uncallMeasProgram of
              Left (FunctionArgumentTypeError msg) ->
                assertBool msg ("must be <->" `isInfixOf` msg)
              Left err -> assertFailure ("expected FunctionArgumentTypeError, got: " ++ show err)
              Right _ -> assertFailure "expected uncall meas to be rejected"
        , testCase "lift not typechecks at Qubit" $
            case typeCheck liftNotProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "lift X is rejected" $
            case typeCheck liftXProgram of
              Left (FunctionArgumentTypeError msg) ->
                assertBool msg ("lift expects a bit type" `isInfixOf` msg)
              Left err -> assertFailure ("expected FunctionArgumentTypeError, got: " ++ show err)
              Right _ -> assertFailure "expected lift X to be rejected"
        , testCase "ctrl X on a pair typechecks" $
            case typeCheck ctrlXProgram of
              Left err -> assertFailure ("expected success, got: " ++ show err)
              Right _ -> pure ()
        , testCase "ctrl X on one qubit is rejected" $
            case typeCheck ctrlNotPairProgram of
              Left (FunctionArgumentTypeError msg) ->
                assertBool msg ("ctrl expects a pair" `isInfixOf` msg)
              Left err -> assertFailure ("expected FunctionArgumentTypeError, got: " ++ show err)
              Right _ -> assertFailure "expected ctrl X q to be rejected"
        ]
    ]

qubit :: TypeExpr
qubit = TPrim TQubit

notFunction :: Decl
notFunction = Decl
        { declIdentifier = "not"
        , declType = TReversibleFunction (TPrim TBit) (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "b")
                , clauseRhs =
                    ECase (ELeftExpr (PName "b"))
                      [ (PBitLit 0, ELeftExpr (PBitLit 1))
                      , (PBitLit 1, ELeftExpr (PBitLit 0))
                      ]
                }
            ]
        }

-- | Extract the RHS of the sole clause of a program. Helper function for tests.
soleClauseRhs :: TypedAST.Program -> TypedAST.Expr
soleClauseRhs (TypedAST.Program [d]) =
  case TypedAST.declClauses d of
    [c] -> TypedAST.clauseRhs c
    _ -> error ("expected a single clause, got: " ++ show (TypedAST.declClauses d))
soleClauseRhs p =
  error ("expected a single-decl program, got: " ++ show p)

-- f :: Qubit <-> Qubit
-- f q = g q
-- g :: Qubit <-> Qubit
-- g q = f q
mutualRecursiveProgram :: Program
mutualRecursiveProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction qubit qubit
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "q")
                , clauseRhs = ELeftExpr (PApply (CName "g") (PName "q"))
                }
            ]
        }
    , Decl
        { declIdentifier = "g"
        , declType = TReversibleFunction qubit qubit
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "q")
                , clauseRhs = ELeftExpr (PApply (CName "f") (PName "q"))
                }
            ]
        }
    ]

-- use :: Qubit <-> Qubit
-- use q = idQ q
-- idQ :: Qubit <-> Qubit
-- idQ q = q
forwardCallProgram :: Program
forwardCallProgram =
  Program
    [ Decl
        { declIdentifier = "use"
        , declType = TReversibleFunction qubit qubit
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "q")
                , clauseRhs = ELeftExpr (PApply (CName "idQ") (PName "q"))
                }
            ]
        }
    , Decl
        { declIdentifier = "idQ"
        , declType = TReversibleFunction qubit qubit
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "q")
                , clauseRhs = ELeftExpr (PName "q")
                }
            ]
        }
    ]


-- f :: Qubit[3] <-> Qubit[3]
-- f [q0, q1, q2] = [q0, q1, q2]
vec3ListSugarProgram :: Program
vec3ListSugarProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TVec qubit 3) (TVec qubit 3)
        , declClauses =
            [ FunClause
                { clauseParams = listPattern [PName "q0", PName "q1", PName "q2"]
                , clauseRhs = listExpr [PName "q0", PName "q1", PName "q2"]
                }
            ]
        }
    ]

-- f :: Qubit[0] <-> Qubit[0]
-- f [] = []
vec0NilProgram :: Program
vec0NilProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TVec qubit 0) (TVec qubit 0)
        , declClauses =
            [ FunClause
                { clauseParams = listPattern []
                , clauseRhs = ELeftExpr PNil
                }
            ]
        }
    ]

-- f :: Qubit[3] <-> Qubit[3]
-- f [q0, q1] = q0
vec3WrongLengthProgram :: Program
vec3WrongLengthProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TVec qubit 3) (TVec qubit 3)
        , declClauses =
            [ FunClause
                { clauseParams = listPattern [PName "q0", PName "q1"]
                , clauseRhs = ELeftExpr (PName "q0") -- It will fail here when TC is more complete.
                }
            ]
        }
    ]

-- const0 :: Bit
-- const0 = 0
bitLit0Program :: Program
bitLit0Program =
  Program
    [ Decl
        { declIdentifier = "const0"
        , declType = TNonReversibleFunctionNoArg (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs = ELeftExpr (PBitLit 0)
                }
            ]
        }
    ]

-- f :: Qubit[2]
-- f = qinit 2
qinit2Program :: Program
qinit2Program =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TNonReversibleFunctionNoArg (TVec qubit 2)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs = ELeftExpr (PQinit 2)
                }
            ]
        }
    ]

-- f :: Qubit[3]
-- f = qinit 2
qinit2WrongSizeProgram :: Program
qinit2WrongSizeProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TNonReversibleFunctionNoArg (TVec qubit 3)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs = ELeftExpr (PQinit 2)
                }
            ]
        }
    ]

-- f :: Qubit[3] <-> Qubit[3]
-- f [q0, q1, q2] = [q0, q1]
vec3RhsWrongLengthProgram :: Program
vec3RhsWrongLengthProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TVec qubit 3) (TVec qubit 3)
        , declClauses =
            [ FunClause
                { clauseParams = listPattern [PName "q0", PName "q1", PName "q2"]
                , clauseRhs = listExpr [PName "q0", PName "q1"]
                }
            ]
        }
    ]

-- f :: Bit
-- f = case 0 of {}
emptyCaseProgram :: Program
emptyCaseProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TNonReversibleFunctionNoArg (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs = ECase (ELeftExpr (PBitLit 0)) []
                }
            ]
        }
    ]

-- Z :: Bit
-- Z = 0
declNamedZProgram :: Program
declNamedZProgram =
  Program
    [ Decl
        { declIdentifier = "Z"
        , declType = TNonReversibleFunctionNoArg (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs = ELeftExpr (PBitLit 0)
                }
            ]
        }
    ]

-- f :: Bit
-- f = 0
-- f = 1
duplicateDeclProgram :: Program
duplicateDeclProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TNonReversibleFunctionNoArg (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs = ELeftExpr (PBitLit 0)
                }
            ]
        }
    , Decl
        { declIdentifier = "f"
        , declType = TNonReversibleFunctionNoArg (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs = ELeftExpr (PBitLit 1)
                }
            ]
        }
    ]

-- idQ :: Qubit <-> Qubit
-- idQ q = q
idQubitProgram :: Program
idQubitProgram =
  Program
    [ Decl
        { declIdentifier = "idQ"
        , declType = TReversibleFunction qubit qubit
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "q")
                , clauseRhs = ELeftExpr (PName "q")
                }
            ]
        }
    ]

-- dropQ :: (Qubit, Qubit) -> Bit
-- dropQ (q, q') = q
unusedQubitProgram :: Program
unusedQubitProgram =
  Program
    [ Decl
        { declIdentifier = "dropQ"
        , declType = TNonReversibleFunction (TTuple [qubit, qubit]) (qubit)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "q", PName "q'"])
                , clauseRhs = ELeftExpr (PName "q")
                }
            ]
        }
    ]

-- dupQ :: Qubit -> (Qubit, Qubit)
-- dupQ q = (q, q)
dupQubitProgram :: Program
dupQubitProgram =
  Program
    [ Decl
        { declIdentifier = "dupQ"
        , declType = TNonReversibleFunction qubit (TTuple [qubit, qubit])
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "q")
                , clauseRhs = ELeftExpr (PTuple [PName "q", PName "q"])
                }
            ]
        }
    ]

-- bad :: Qubit[1] <-> Qubit[1]
-- bad [q] = let [r] = qinit 1 in [q]
reversibleCallsQinitProgram :: Program
reversibleCallsQinitProgram =
  Program
    [ Decl
        { declIdentifier = "bad"
        , declType = TReversibleFunction (TVec qubit 1) (TVec qubit 1)
        , declClauses =
            [ FunClause
                { clauseParams = listPattern [PName "q"]
                , clauseRhs =
                    ELet
                      [(listLeftExpr [PName "r"], ELeftExpr (PQinit 1))]
                      (listExpr [PName "q"])
                }
            ]
        }
    ]

-- waste :: Qubit -> Qubit
-- waste q = H q
shouldBeReversibleProgram :: Program
shouldBeReversibleProgram =
  Program
    [ Decl
        { declIdentifier = "waste"
        , declType = TNonReversibleFunction qubit qubit
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "q")
                , clauseRhs = ELeftExpr (PApply (CName "H") (PName "q"))
                }
            ]
        }
    ]

-- idBits :: Bit[2] <-> Bit[2]
-- idBits [b0, b1] = [b0, b1]
bit2ReversibleOkProgram :: Program
bit2ReversibleOkProgram =
  Program
    [ Decl
        { declIdentifier = "idBits"
        , declType = TReversibleFunction (TVec (TPrim TBit) 2) (TVec (TPrim TBit) 2)
        , declClauses =
            [ FunClause
                { clauseParams = listPattern [PName "b0", PName "b1"]
                , clauseRhs = listExpr [PName "b0", PName "b1"]
                }
            ]
        }
    ]

-- swap :: (Qubit, Bit) <-> (Bit, Qubit)
-- swap (q, b) = (b, q)
qubitBitSwapProgram :: Program
qubitBitSwapProgram =
  Program
    [ Decl
        { declIdentifier = "swap"
        , declType = TReversibleFunction (TTuple [qubit, TPrim TBit]) (TTuple [TPrim TBit, qubit])
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "q", PName "b"])
                , clauseRhs = ELeftExpr (PTuple [PName "b", PName "q"])
                }
            ]
        }
    ]

-- onFirstTwo :: (Qubit, Qubit, Qubit[2]) <-> Qubit[4]
-- onFirstTwo (q0, q1, qs) =
--   let out = q0 : q1 : qs in out
consTailLetProgram :: Program
consTailLetProgram =
  Program
    [ Decl
        { declIdentifier = "onFirstTwo"
        , declType = TReversibleFunction (TTuple [qubit, qubit, TVec qubit 2]) (TVec qubit 4)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "q0", PName "q1", PName "qs"])
                , clauseRhs =
                    ELet
                      [ ( PName "out"
                        , ELeftExpr (PCons (PName "q0") (PCons (PName "q1") (PName "qs")))
                        )
                      ]
                      (ELeftExpr (PName "out"))
                }
            ]
        }
    ]

-- pack :: (Qubit, Qubit) <-> Qubit[2]
-- pack (q0, q1) = [q0, q1]
qubitPairToVecProgram :: Program
qubitPairToVecProgram =
  Program
    [ Decl
        { declIdentifier = "pack"
        , declType = TReversibleFunction (TTuple [qubit, qubit]) (TVec qubit 2)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "q0", PName "q1"])
                , clauseRhs = listExpr [PName "q0", PName "q1"]
                }
            ]
        }
    ]

-- bad :: (Qubit, Bit) <-> Qubit[2]
-- bad (q, b) = [q, q]
qubitBitToVecProgram :: Program
qubitBitToVecProgram =
  Program
    [ Decl
        { declIdentifier = "bad"
        , declType = TReversibleFunction (TTuple [qubit, TPrim TBit]) (TVec qubit 2)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "q", PName "b"])
                , clauseRhs = listExpr [PName "q", PName "q"]
                }
            ]
        }
    ]

-- bad :: Bit[2] <-> Bit[3]
-- bad [b0, b1] = [b0, b1, 0]
bit2ReversibleBadProgram :: Program
bit2ReversibleBadProgram =
  Program
    [ Decl
        { declIdentifier = "bad"
        , declType = TReversibleFunction (TVec (TPrim TBit) 2) (TVec (TPrim TBit) 3)
        , declClauses =
            [ FunClause
                { clauseParams = listPattern [PName "b0", PName "b1"]
                , clauseRhs = listExpr [PName "b0", PName "b1", PBitLit 0]
                }
            ]
        }
    ]


-- f :: (Bit, Bit) <-> (Bit, Bit)
-- f (b, c) =
--   case b of
--     0 -> let p = case c of 0 -> 0; 1 -> 1 in (0, p)
--     1 -> let p = case c of 0 -> 0; 1 -> 1 in (1, p)
letAroundInnerCaseProgram :: Program
letAroundInnerCaseProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType =
            TReversibleFunction
              (TTuple [TPrim TBit, TPrim TBit])
              (TTuple [TPrim TBit, TPrim TBit])
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "b", PName "c"])
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "b"))
                      [ ( PBitLit 0
                        , ELet
                            [ ( PName "p"
                              , ECase
                                  (ELeftExpr (PName "c"))
                                  [ (PBitLit 0, ELeftExpr (PBitLit 0))
                                  , (PBitLit 1, ELeftExpr (PBitLit 1))
                                  ]
                              )
                            ]
                            (ELeftExpr (PTuple [PBitLit 0, PName "p"]))
                        )
                      , ( PBitLit 1
                        , ELet
                            [ ( PName "p"
                              , ECase
                                  (ELeftExpr (PName "c"))
                                  [ (PBitLit 0, ELeftExpr (PBitLit 0))
                                  , (PBitLit 1, ELeftExpr (PBitLit 1))
                                  ]
                              )
                            ]
                            (ELeftExpr (PTuple [PBitLit 1, PName "p"]))
                        )
                      ]
                }
            ]
        }
    ]

-- f :: (Bit, Bit) <-> (Bit, Bit)
-- f (b, c) =
--   case b of
--     0 -> case c of 0 -> (0, 0); 1 -> (0, 1)
--     1 -> case c of 0 -> (1, 0); 1 -> (1, 1)
nestedBitCaseProgram :: Program
nestedBitCaseProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType =
            TReversibleFunction
              (TTuple [TPrim TBit, TPrim TBit])
              (TTuple [TPrim TBit, TPrim TBit])
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "b", PName "c"])
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "b"))
                      [ ( PBitLit 0
                        , ECase
                            (ELeftExpr (PName "c"))
                            [ (PBitLit 0, ELeftExpr (PTuple [PBitLit 0, PBitLit 0]))
                            , (PBitLit 1, ELeftExpr (PTuple [PBitLit 0, PBitLit 1]))
                            ]
                        )
                      , ( PBitLit 1
                        , ECase
                            (ELeftExpr (PName "c"))
                            [ (PBitLit 0, ELeftExpr (PTuple [PBitLit 1, PBitLit 0]))
                            , (PBitLit 1, ELeftExpr (PTuple [PBitLit 1, PBitLit 1]))
                            ]
                        )
                      ]
                }
            ]
        }
    ]  

-- f :: (Qubit, Bit, Bit) <-> (Qubit, Bit, Bit)
-- f (q, b, c) =
--   case b of
--     0 -> let p = case c of 0 -> 0; 1 -> 1 in (q, 0, p)
--     1 -> let p = case c of 0 -> 0; 1 -> 1 in (q, 1, p)
letAroundInnerCaseOuterVarProgram :: Program
letAroundInnerCaseOuterVarProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType =
            TReversibleFunction
              (TTuple [qubit, TPrim TBit, TPrim TBit])
              (TTuple [qubit, TPrim TBit, TPrim TBit])
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "q", PName "b", PName "c"])
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "b"))
                      [ ( PBitLit 0
                        , ELet
                            [ ( PName "p"
                              , ECase
                                  (ELeftExpr (PName "c"))
                                  [ (PBitLit 0, ELeftExpr (PBitLit 0))
                                  , (PBitLit 1, ELeftExpr (PBitLit 1))
                                  ]
                              )
                            ]
                            (ELeftExpr (PTuple [PName "q", PBitLit 0, PName "p"]))
                        )
                      , ( PBitLit 1
                        , ELet
                            [ ( PName "p"
                              , ECase
                                  (ELeftExpr (PName "c"))
                                  [ (PBitLit 0, ELeftExpr (PBitLit 0))
                                  , (PBitLit 1, ELeftExpr (PBitLit 1))
                                  ]
                              )
                            ]
                            (ELeftExpr (PTuple [PName "q", PBitLit 1, PName "p"]))
                        )
                      ]
                }
            ]
        }
    ]


-- f :: (Bit, Bit, Bit, Bit) <-> (Bit, Bit, Bit, Bit)
-- for every literal pair a, d:
-- f (a, b1, d, b2) =
--   let (b, b') = case b1 of 0 -> (a, 0); 1 -> (a, 1)
--   in case b2 of
--        0 -> (b, b', d, 0)
--        1 -> (b, b', d, 1)
letAndBodyMixedProgram :: Program
letAndBodyMixedProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction bit4 bit4
        , declClauses = [clause a d | a <- [0, 1], d <- [0, 1]]
        }
    ]
  where
    bit = TPrim TBit
    bit4 = TTuple [bit, bit, bit, bit]
    clause a d =
      FunClause
        { clauseParams =
            PLeftExpr (PTuple [PBitLit a, PName "b1", PBitLit d, PName "b2"])
        , clauseRhs =
            ELet
              [ ( PTuple [PName "b", PName "b'"]
                , ECase (ELeftExpr (PName "b1"))
                    [ (PBitLit 0, ELeftExpr (PTuple [PBitLit a, PBitLit 0]))
                    , (PBitLit 1, ELeftExpr (PTuple [PBitLit a, PBitLit 1]))
                    ]
                )
              ]
              ( ECase (ELeftExpr (PName "b2"))
                  [ (PBitLit 0, ELeftExpr (PTuple [PName "b", PName "b'", PBitLit d, PBitLit 0]))
                  , (PBitLit 1, ELeftExpr (PTuple [PName "b", PName "b'", PBitLit d, PBitLit 1]))
                  ]
              )
        }

-- flipFirst :: Bit[4] <-> Bit[4]
-- flipFirst xs = case xs of
--   0 : bs -> 1 : bs
--   1 : bs -> 0 : bs
bit4FlipFirstProgram :: Program
bit4FlipFirstProgram =
  Program
    [ Decl
        { declIdentifier = "flipFirst"
        , declType = TReversibleFunction bit4 bit4
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "xs")
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "xs"))
                      [ ( PCons (PBitLit 0) (PName "bs")
                        , ELeftExpr (PCons (PBitLit 1) (PName "bs"))
                        )
                      , ( PCons (PBitLit 1) (PName "bs")
                        , ELeftExpr (PCons (PBitLit 0) (PName "bs"))
                        )
                      ]
                }
            ]
        }
    ]
  where
    bit4 = TVec (TPrim TBit) 4

-- bad :: Bit <-> Bit
-- bad b = case b of
--   0 -> 0
--   1 -> 0
sameBitCaseProgram :: Program
sameBitCaseProgram =
  Program
    [ Decl
        { declIdentifier = "bad"
        , declType = TReversibleFunction (TPrim TBit) (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "b")
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "b"))
                      [ (PBitLit 0, ELeftExpr (PBitLit 0))
                      , (PBitLit 1, ELeftExpr (PBitLit 0))
                      ]
                }
            ]
        }
    ]


-- f 0 = 0
-- f 1 = let x = not 1 in x
letNotOverlapsZeroProgram :: Program
letNotOverlapsZeroProgram =
  Program
    [ notFunction
    , Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TPrim TBit) (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PBitLit 0)
                , clauseRhs = ELeftExpr (PBitLit 0)
                }
            , FunClause
                { clauseParams = PLeftExpr (PBitLit 1)
                , clauseRhs =
                    ELet
                      [(PName "x", ELeftExpr (PApply (CName "not") (PBitLit 1)))]
                      (ELeftExpr (PName "x"))
                }
            ]
        }
    ]


-- bad :: Bit <-> Bit
-- bad 0 = not 1
-- bad 1 = 0
notOverlapsZeroProgram :: Program
notOverlapsZeroProgram =
  Program
    [ notFunction
    , Decl
        { declIdentifier = "bad"
        , declType = TReversibleFunction (TPrim TBit) (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PBitLit 0)
                , clauseRhs = ELeftExpr (PApply (CName "not") (PBitLit 1))
                }
            , FunClause
                { clauseParams = PLeftExpr (PBitLit 1)
                , clauseRhs = ELeftExpr (PBitLit 0)
                }
            ]
        }
    ]

-- ok :: Bit <-> Bit
-- ok 0 = 1
-- ok 1 = 0
bitNotClausesProgram :: Program
bitNotClausesProgram =
  Program
    [ notFunction
    ]


-- dup :: Qubit <-> Qubit
-- dup q = q
-- dup p = p
twoQubitClausesProgram :: Program
twoQubitClausesProgram =
  Program
    [ Decl
        { declIdentifier = "dup"
        , declType = TReversibleFunction qubit qubit
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "q")
                , clauseRhs = ELeftExpr (PName "q")
                }
            , FunClause
                { clauseParams = PLeftExpr (PName "p")
                , clauseRhs = ELeftExpr (PName "p")
                }
            ]
        }
    ]


-- f : Bit <-> Bit
-- f b =
--   let x = not 1 in
--     case b of
--       0 -> x
--       1 -> x

letNotCaseOverlapsZeroProgram :: Program
letNotCaseOverlapsZeroProgram =
  Program
    [ notFunction
    , Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TPrim TBit) (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "b")
                , clauseRhs =
                    ELet
                      [ (PName "x", ELeftExpr (PApply (CName "not") (PBitLit 1))) ]
                      (ECase (ELeftExpr (PName "b"))
                        [ (PBitLit 0, ELeftExpr (PName "x"))
                        , (PBitLit 1, ELeftExpr (PName "x"))
                        ]
                      )
                }
            ]
        }
    ]

-- f :: Bit <-> Bit
-- f b = let y = case b of
--                 0 -> 0
--                 1 -> 0
--       in y
letCaseOverlapsZeroProgram :: Program
letCaseOverlapsZeroProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TPrim TBit) (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "b")
                , clauseRhs =
                    ELet
                      [ ( PName "y"
                        , ECase (ELeftExpr (PName "b"))
                            [ (PBitLit 0, ELeftExpr (PBitLit 0))
                            , (PBitLit 1, ELeftExpr (PBitLit 0))
                            ]
                        )
                      ]
                      (ELeftExpr (PName "y"))
                }
            ]
        }
    ]

-- f b = case b of
--   0 -> 0
--   1 -> b
caseZeroAgainstOneDecl :: Program
caseZeroAgainstOneDecl =
  Program 
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TPrim TBit) (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "b")
                , clauseRhs = ECase (ELeftExpr (PName "b")) 
                    [ (PBitLit 0, ELeftExpr (PBitLit 0))
                    , (PBitLit 1, ELeftExpr (PName "b"))
                    ]
                }
            ]
        }
    ]

-- f :: (Bit, Bit) <-> (Bit, Bit)
-- f (b, c) = case c of
--   0 -> (not b, 1)
--   1 -> (b, 0)
-- b stays in the first component. The second component is not c.
caseNotFixedWireProgram :: Program
caseNotFixedWireProgram =
  Program
    [ notFunction
    , Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction bit2 bit2
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "b", PName "c"])
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "c"))
                      [ (PBitLit 0, ELeftExpr (PTuple [PApply (CName "not") (PName "b"), PBitLit 1]))
                      , (PBitLit 1, ELeftExpr (PTuple [PName "b", PBitLit 0]))
                      ]
                }
            ]
        }
    ]
  where
    bit2 = TTuple [TPrim TBit, TPrim TBit]

-- f :: (Bit[2], Bit) <-> (Bit, Bit, Bit)
-- f (bs, x) = case bs of
--   [0, 0] -> (0, 0, x)
--   [0, 1] -> (0, 1, x)
--   [1, 0] -> (1, 1, x)
--   [1, 1] -> (1, 0, x)
bit2CnotKeepXProgram :: Program
bit2CnotKeepXProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TTuple [TVec bit 2, bit]) (TTuple [bit, bit, bit])
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "bs", PName "x"])
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "bs"))
                      [ (listLeftExpr [PBitLit 0, PBitLit 0], out 0 0)
                      , (listLeftExpr [PBitLit 0, PBitLit 1], out 0 1)
                      , (listLeftExpr [PBitLit 1, PBitLit 0], out 1 1)
                      , (listLeftExpr [PBitLit 1, PBitLit 1], out 1 0)
                      ]
                }
            ]
        }
    ]
  where
    bit = TPrim TBit
    out a b = ELeftExpr (PTuple [PBitLit a, PBitLit b, PName "x"])

-- f :: (Bit[2], Bit) <-> (Bit, Bit, Bit)
-- f (bs, x) = case bs of
--   [0, 0] -> (0, 1, x)
--   [0, 1] -> (0, 1, x)
--   [1, 0] -> (1, 0, x)
--   [1, 1] -> (1, 0, x)
bit2KeepXProgram :: Program
bit2KeepXProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TTuple [TVec bit 2, bit]) (TTuple [bit, bit, bit])
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "bs", PName "x"])
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "bs"))
                      [ (listLeftExpr [PBitLit 0, PBitLit 1], out 0 0)
                      , (listLeftExpr [PBitLit 0, PBitLit 1], out 0 1)
                      , (listLeftExpr [PBitLit 1, PBitLit 0], out 1 1)
                      , (listLeftExpr [PBitLit 1, PBitLit 0], out 1 0)
                      ]
                }
            ]
        }
    ]
  where
    bit = TPrim TBit
    out a b = ELeftExpr (PTuple [PBitLit a, PBitLit b, PName "x"])

-- f :: (Bit, Bit) <-> (Bit, Bit)
-- f (b, c) = case c of
--   0 -> (not b, 1)
--   1 -> (0, b)
-- b changes component with c. (b = 1, c = 0) and (b = 1, c = 1) both give (0, 1).
caseConditionalSwapProgram :: Program
caseConditionalSwapProgram =
  Program
    [ notFunction
    , Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction bit2 bit2
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "b", PName "c"])
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "c"))
                      [ (PBitLit 0, ELeftExpr (PTuple [PApply (CName "not") (PName "b"), PBitLit 1]))
                      , (PBitLit 1, ELeftExpr (PTuple [PBitLit 0, PName "b"]))
                      ]
                }
            ]
        }
    ]
  where
    bit2 = TTuple [TPrim TBit, TPrim TBit]

-- f :: (Bit, Bit) <-> (Bit, Bit)
-- f (b, c) = case c of
--   0 -> (0, b)
--   1 -> (0, not b)
-- (b = 1, c = 0) and (b = 0, c = 1) both give (0, 1).
sameNameOverlapProgram :: Program
sameNameOverlapProgram =
  Program
    [ notFunction
    , Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction bit2 bit2
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "b", PName "c"])
                , clauseRhs =
                    ECase (ELeftExpr (PName "c"))
                      [ (PBitLit 0, ELeftExpr (PTuple [PBitLit 0, PName "b"]))
                      , (PBitLit 1, ELeftExpr (PTuple [PBitLit 0, PApply (CName "not") (PName "b")]))
                      ]
                }
            ]
        }
    ]
  where
    bit2 = TTuple [TPrim TBit, TPrim TBit]


-- This function is not atomically/locally reversible, 
-- f :: (Bit, Bit) <-> (Bit, Bit)
-- f (c, b) =
--   let b' = case c of
--              0 -> b
--              1 -> not b
--   in (c, b')
bitCnotProgram :: Program
bitCnotProgram =
  Program
    [ notFunction
    , Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction bit2 bit2
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "c", PName "b"])
                , clauseRhs =
                    ELet
                      [ ( PName "b'"
                        , ECase (ELeftExpr (PName "c"))
                            [ (PBitLit 0, ELeftExpr (PName "b"))
                            , (PBitLit 1, ELeftExpr (PApply (CName "not") (PName "b")))
                            ]
                        )
                      ]
                      (ELeftExpr (PTuple [PName "c", PName "b'"]))
                }
            ]
        }
    ]
  where
    bit2 = TTuple [TPrim TBit, TPrim TBit]


-- This function is not atomically/locally reversible, 
-- f :: (Bit, Bit) <-> (Bit, Bit)
-- f (c, b) =
--   let b' = case c of
--              0 -> b
--              1 -> b
--   in (c, b')
notAtomicallyReversibleProgram :: Program
notAtomicallyReversibleProgram =
  Program
    [ notFunction
    , Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction bit2 bit2
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "c", PName "b"])
                , clauseRhs =
                    ELet
                      [ ( PName "b'"
                        , ECase (ELeftExpr (PName "c"))
                            [ (PBitLit 0, ELeftExpr (PName "b"))
                            , (PBitLit 1, ELeftExpr (PName "b"))
                            ]
                        )
                      ]
                      (ELeftExpr (PTuple [PName "c", PName "b'"]))
                }
            ]
        }
    ]
  where
    bit2 = TTuple [TPrim TBit, TPrim TBit]

-- f :: Bit[4] <-> Bit[4]
-- f 0:qs = 1:qs
-- f 1:qs = 0:qs
bit4MultiClauseProgram :: Program
bit4MultiClauseProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TVec (TPrim TBit) 4) (TVec (TPrim TBit) 4)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PCons (PBitLit 0) (PName "qs"))
                , clauseRhs = ELeftExpr (PCons (PBitLit 1) (PName "qs"))
                }
            , FunClause
                { clauseParams = PLeftExpr (PCons (PBitLit 1) (PName "qs"))
                , clauseRhs = ELeftExpr (PCons (PBitLit 0) (PName "qs"))
                }
            ]
        }
    ]

-- f :: (Bit, Bit) <-> (Bit, Bit)
-- f (b0, b1) =
--   case (b0, b1) of
--     (0, 0) -> (0, 0)
--     (0, 1) -> (0, 1)
--     (1, q) -> (1, q)
asymmetricBitCaseProgram :: Program
asymmetricBitCaseProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TTuple [bit, bit]) (TTuple [bit, bit])
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "b0", PName "b1"])
                , clauseRhs =
                    ECase
                      (ELeftExpr (PTuple [PName "b0", PName "b1"]))
                      [ ( PTuple [PBitLit 0, PBitLit 0]
                        , ELeftExpr (PTuple [PBitLit 0, PBitLit 0])
                        )
                      , ( PTuple [PBitLit 0, PBitLit 1]
                        , ELeftExpr (PTuple [PBitLit 0, PBitLit 1])
                        )
                      , ( PTuple [PBitLit 1, PName "q"]
                        , ELeftExpr (PTuple [PBitLit 1, PName "q"])
                        )
                      ]
                }
            ]
        }
    ]
  where
    bit = TPrim TBit


checkExample :: FilePath -> IO ()
checkExample fname = do
  let path = "example_programs" </> fname
  source <- readFile path
  case parseProtoQfun path source of
    Left err -> assertFailure ("parse " ++ path ++ ": " ++ err)
    Right prog ->
      case typeCheck prog of
        Left err -> assertFailure ("typecheck " ++ path ++ ": " ++ show err)
        Right _ -> pure ()


-- use q = uncall meas q
uncallMeasProgram :: Program
uncallMeasProgram =
  Program
    [ Decl
        { declIdentifier = "use"
        , declType = TNonReversibleFunction qubit (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "q")
                , clauseRhs = ELeftExpr (PApply (CUncall "meas") (PName "q"))
                }
            ]
        }
    ]

-- use q = lift not q
liftNotProgram :: Program
liftNotProgram =
  Program
    [ notFunction
    , Decl
        { declIdentifier = "use"
        , declType = TReversibleFunction qubit qubit
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "q")
                , clauseRhs = ELeftExpr (PApply (CLift "not") (PName "q"))
                }
            ]
        }
    ]

-- bad q = lift X q
liftXProgram :: Program
liftXProgram =
  Program
    [ Decl
        { declIdentifier = "bad"
        , declType = TReversibleFunction qubit qubit
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "q")
                , clauseRhs = ELeftExpr (PApply (CLift "X") (PName "q"))
                }
            ]
        }
    ]

-- cx (c, t) = ctrl X (c, t)
ctrlXProgram :: Program
ctrlXProgram =
  Program
    [ Decl
        { declIdentifier = "cx"
        , declType = TReversibleFunction (TTuple [qubit, qubit]) (TTuple [qubit, qubit])
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PTuple [PName "c", PName "t"])
                , clauseRhs =
                    ELeftExpr (PApply (CCtrl "X") (PTuple [PName "c", PName "t"]))
                }
            ]
        }
    ]

-- bad q = ctrl X q
ctrlNotPairProgram :: Program
ctrlNotPairProgram =
  Program
    [ Decl
        { declIdentifier = "bad"
        , declType = TReversibleFunction qubit qubit
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "q")
                , clauseRhs = ELeftExpr (PApply (CCtrl "X") (PName "q"))
                }
            ]
        }
    ]