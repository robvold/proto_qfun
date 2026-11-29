module Main (main) where

import AST as AST
import Compile.Eval
  ( defaultRng,
    evalOutcomes,
    evalProgramWith,
  )
import Compiler (compile)
import qualified HQP.QOp.Syntax as HQP
import Parser (parseProtoQfun)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import TypeChecker (typeCheck)
import Compile.Error (CompileError(..))
import TypedAST as T
import Types as Types
import Compile.Helpers (at1)
main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Compiler"
    [ testGroup
      "Example Programs"
        [ testCase "quantumTeleport and quantumTeleport2 compile to the same HQP" $ do -- This one might get removed, and doesn't necessarily need to be true.
            let path = "example_programs/quantum_teleportation.qf"
            src <- readFile path
            case parseProtoQfun path src of
              Left err -> assertFailure err
              Right prog -> do
                nested <- compileEntry "quantumTeleport" prog
                listed <- compileEntry "quantumTeleport2" prog
                nested @?= listed
        , testCase "Bell pair: measured bits are correlated" $ do
            hqp <- compileFile "example_programs/bell_pair_measure.qf"
            mapM_ (assertBell hqp) [defaultRng, 0.0 : defaultRng, 0.9 : defaultRng]
        , testCase "feed-forward: second bit equals the first" $ do
            hqp <- compileFile "example_programs/measurement_feedforward.qf"
            mapM_ (assertFeedForward hqp) [defaultRng, 0.0 : defaultRng, 0.9 : defaultRng]
        , testCase "teleport |000⟩: Alice's two bits are measured" $ do
            hqp <- compileFile "example_programs/quantum_teleportation.qf"
            mapM_
              (assertTwoBits hqp)
              [defaultRng, 0.0 : 0.0 : defaultRng, 0.9 : 0.9 : defaultRng]
        ]
    , testGroup
      "Correct circuit created"
      [ testCase "nested bell case compiles" $
          case compile caseTestingProgram of
            Left err -> assertFailure ("compile: " ++ show err)
            Right hqp -> hqp @?= caseTestingProgramHQP
        , testCase "conditional swap case compiles" $
          case compile conditionalSwapProgram of
            Left err -> assertFailure ("compile: " ++ show err)
            Right hqp -> hqp @?= conditionalSwapProgramHQP
        , testCase "normal leteral cnot case compiles" $
            case compile cnotProgram of
              Left err -> assertFailure ("compile: " ++ show err)
              Right hqp -> hqp @?= cnotProgramHQP
        , testCase "flipped leteral cnot case compiles" $ -- Will TC but not compile due to compiler design.
            case compile flippedCnotProgram of
              Left (InvalidCaseError _) -> pure () 
              Left err -> assertFailure ("compile, expected InvalidCaseError, got: " ++ show err)
              Right _ -> assertFailure ("compile, expected InvalidCaseError but got success")
        , testCase "uncall X is the adjoint of X" $
            case compile uncallXProgram of
              Left err -> assertFailure ("compile: " ++ show err)
              Right hqp -> hqp @?= uncallXProgramHQP
        , testCase "uncall cycle returns the inverse wire order" $
            case compile uncallCycleProgram of
              Left err -> assertFailure ("compile: " ++ show err)
              Right hqp -> hqp @?= uncallCycleProgramHQP
        , testCase "lift not compiles to X" $
            case compile liftNotProgram of
              Left err -> assertFailure ("compile: " ++ show err)
              Right hqp -> hqp @?= liftNotProgramHQP
      ]
    ]

assertBell :: HQP.Program -> [Double] -> IO ()
assertBell hqp rng =
  case evalProgramWith rng hqp of
    Left err -> assertFailure ("eval: " ++ err)
    Right result ->
      case evalOutcomes result of
        [b0, b1] ->
          assertBool ("Bell bits not correlated: " ++ show (b0, b1)) (b0 == b1)
        other ->
          assertFailure ("expected 2 bits, got " ++ show other)

assertFeedForward :: HQP.Program -> [Double] -> IO ()
assertFeedForward hqp rng =
  case evalProgramWith rng hqp of
    Left err -> assertFailure ("eval: " ++ err)
    Right result ->
      case evalOutcomes result of
        [b1, b0] ->
          assertBool
            ("feed-forward bits differ: " ++ show (b0, b1))
            (b0 == b1)
        other ->
          assertFailure ("expected 2 bits, got " ++ show other)

assertTwoBits :: HQP.Program -> [Double] -> IO ()
assertTwoBits hqp rng =
  case evalProgramWith rng hqp of
    Left err -> assertFailure ("eval: " ++ err)
    Right result ->
      length (evalOutcomes result) @?= 2

-- Helper functions:

compileFile :: FilePath -> IO HQP.Program
compileFile path = do
  src <- readFile path
  case parseProtoQfun path src of
    Left err -> assertFailure err
    Right prog ->
      case typeCheck prog of
        Left err -> assertFailure ("typecheck: " ++ show err)
        Right typed ->
          case compile typed of
            Left err -> assertFailure ("compile: " ++ show err)
            Right hqp -> pure hqp

-- | Compile the program given quantum teleport function name.
compileEntry :: String -> AST.Program -> IO HQP.Program
compileEntry name prog =
  case typeCheck (setMain name prog) of
    Left err -> assertFailure ("typecheck " ++ name ++ ": " ++ show err)
    Right typed ->
      case compile typed of
        Left err -> assertFailure ("compile " ++ name ++ ": " ++ show err)
        Right hqp -> pure hqp

-- | Set the main entry point to the given quantum teleport function.
setMain :: String -> AST.Program -> AST.Program
setMain name (AST.Program decls) = AST.Program (map fixDecl decls)
  where
    fixDecl d
      | AST.declIdentifier d == "main" =
          d
            { AST.declClauses =
                [ AST.FunClause
                    { clauseParams = AST.PNoArg
                    , clauseRhs = AST.ELeftExpr (AST.PName name)
                    }
                ]
            }
      | otherwise = d


-- main :: Bit[3]
-- main = testProg (qinit 3)
--
-- testProg :: Qubit[3] -> Bit[3]
-- testProg [q1, q2, q3] =
--   let [b1, b2] = measure [q1, q2]
--   in case b1 of
--        0 -> let [b2', b3'] = functionThatTakesABitAndAQubit (b2, q3) in [0, b2', b3']
--        1 -> case b2 of
--               0 -> [1, 0, meas (H q3)]
--               1 -> [1, 1, meas (H (X q3))]
--
-- functionThatTakesABitAndAQubit :: (Bit, Qubit) -> Bit[2]
-- functionThatTakesABitAndAQubit (b, q) =
--   let bq = meas q in [b, bq]
caseTestingProgram :: T.Program
caseTestingProgram =
  T.Program
    [ T.Decl
        { T.declIdentifier = "main"
        , T.declType = T.TNonReversibleFunctionNoArg (T.TVec bitTy 3)
        , T.declClauses =
            [ T.FunClause
                { T.clauseParams = T.PNoArg
                , T.clauseRhs =
                    T.ELeftExpr
                      ( T.PAppFunction
                          "testProg"
                          (T.PQinit 3)
                      )
                }
            ]
        }
    , T.Decl
        { T.declIdentifier = "testProg"
        , T.declType = T.TNonReversibleFunction (T.TVec qubit 3) (T.TVec bitTy 3)
        , T.declClauses =
            [ T.FunClause
                { T.clauseParams = T.PLeftExpr (list [T.PVar "q1", T.PVar "q2", T.PVar "q3"])
                , T.clauseRhs =
                    T.ELetExpr
                      ( T.PLeftExpr (list [T.PVar "b1", T.PVar "b2"])
                        , T.ELeftExpr
                            (T.PBuiltin T.BMeasure (list [T.PVar "q1", T.PVar "q2"]))
                      )
                      ( T.ECase
                          (T.ELeftExpr (T.PVar "b1"))
                          [ ( bit False
                            , T.ELetExpr
                                ( T.PLeftExpr (list [T.PVar "b2'", T.PVar "b3'"])
                                , T.ELeftExpr
                                    ( T.PAppFunction
                                        "functionThatTakesABitAndAQubit"
                                        (T.PTuple [T.PVar "b2", T.PVar "q3"])
                                    )
                                )
                                (elist [bit False, T.PVar "b2'", T.PVar "b3'"])
                            )
                          , ( bit True
                            , T.ECase
                                (T.ELeftExpr (T.PVar "b2"))
                                [ ( bit False
                                  , elist
                                      [ bit True
                                      , bit False
                                      , T.PBuiltin T.BMeas (T.PBuiltin T.BH (T.PVar "q3"))
                                      ]
                                  )
                                , ( bit True
                                  , elist
                                      [ bit True
                                      , bit True
                                      , T.PBuiltin
                                          T.BMeas
                                          (T.PBuiltin T.BH (T.PBuiltin T.BX (T.PVar "q3")))
                                      ]
                                  )
                                ]
                            )
                          ]
                      )
                }
            ]
        }
    , T.Decl
        { T.declIdentifier = "functionThatTakesABitAndAQubit"
        , T.declType = T.TNonReversibleFunction (T.TTuple [bitTy, qubit]) (T.TVec bitTy 2)
        , T.declClauses =
            [ T.FunClause
                { T.clauseParams = T.PLeftExpr (T.PTuple [T.PVar "b", T.PVar "q"])
                , T.clauseRhs =
                    T.ELetExpr
                      ( T.PLeftExpr (T.PVar "bq")
                        , T.ELeftExpr (T.PBuiltin T.BMeas (T.PVar "q"))
                      )
                      (elist [T.PVar "b", T.PVar "bq"])
                }
            ]
        }
    ]
  where
    bitTy = T.TPrim T.TBit
    qubit = T.TPrim T.TQubit
    bit b = T.PDataType (T.LitBit (Types.Bit b))
    list = foldr T.PCons T.PNil
    elist = T.ELeftExpr . list

caseTestingProgramHQP :: HQP.Program
caseTestingProgramHQP =
  [ HQP.Measure [0, 1]
  , HQP.Unitary (HQP.DirectSum (HQP.Id 2) onB2)
  , HQP.Measure [2]
  ]
  where
    h1 = at1 1 0 HQP.H
    x1 = at1 1 0 HQP.X
    onB2 = HQP.DirectSum h1 (HQP.Compose h1 x1)



-- main :: Bit[3]
-- main = 
--   let [q0, q1, q2] = qinit 3
--       q1' = X q1
--       b0 = meas (H q0)
--   in case b0 of
--        0 -> let [b1, b2] = measure [q1', q2] in [0, b1, b2]
--        1 -> let [b1, b2] = measure [q1', q2] in [1, b2, b1]
conditionalSwapProgram :: T.Program
conditionalSwapProgram =
  T.Program
    [ T.Decl
        { T.declIdentifier = "main"
        , T.declType = T.TNonReversibleFunctionNoArg (T.TVec bitTy 3)
        , T.declClauses =
            [ T.FunClause
                { T.clauseParams = T.PNoArg
                , T.clauseRhs =
                    T.ELetExpr
                      ( T.PLeftExpr (list [T.PVar "q0", T.PVar "q1", T.PVar "q2"])
                      , T.ELeftExpr (T.PQinit 3)
                      )
                      ( T.ELetExpr
                          ( T.PLeftExpr (T.PVar "q1'")
                          , T.ELeftExpr (T.PBuiltin T.BX (T.PVar "q1"))
                          )
                          ( T.ELetExpr
                              ( T.PLeftExpr (T.PVar "b0")
                              , T.ELeftExpr (T.PBuiltin T.BMeas (T.PBuiltin T.BH (T.PVar "q0")))
                              )
                              ( T.ECase
                                  (T.ELeftExpr (T.PVar "b0"))
                                  [ ( bit False
                                    , T.ELetExpr
                                        ( T.PLeftExpr (list [T.PVar "b1", T.PVar "b2"])
                                        , T.ELeftExpr
                                            ( T.PBuiltin
                                                T.BMeasure
                                                (list [T.PVar "q1'", T.PVar "q2"])
                                            )
                                        )
                                        (elist [bit False, T.PVar "b1", T.PVar "b2"])
                                    )
                                  , ( bit True
                                    , T.ELetExpr
                                        ( T.PLeftExpr (list [T.PVar "b1", T.PVar "b2"])
                                        , T.ELeftExpr
                                            ( T.PBuiltin
                                                T.BMeasure
                                                (list [T.PVar "q1'", T.PVar "q2"])
                                            )
                                        )
                                        (elist [bit True, T.PVar "b2", T.PVar "b1"])
                                    )
                                  ]
                              )
                          )
                      )
                }
            ]
        }
    ]
  where
    bitTy = T.TPrim T.TBit
    bit b = T.PDataType (T.LitBit (Types.Bit b))
    list = foldr T.PCons T.PNil
    elist = T.ELeftExpr . list

conditionalSwapProgramHQP :: HQP.Program
conditionalSwapProgramHQP =
  [ HQP.Unitary (HQP.Compose (at1 3 0 HQP.H) (at1 3 1 HQP.X))
  , HQP.Measure [0]
  , HQP.Unitary (HQP.DirectSum (HQP.Id 2) (HQP.Permute [1, 0]))
  , HQP.Measure [1, 2]
  ]



-- (b0, b1) -> (b0, b0 XOR b1)
-- main :: Bit[2]
-- main = 
--   let [q0, q1] = qinit 2
--       [b0, b1] = measure [q0, q1]
--   in case [b0, b1] of
--        [0, 0] -> [0, 0]
--        [0, 1] -> [0, 1]
--        [1, 0] -> [1, 1]
--        [1, 1] -> [1, 0]
cnotProgram :: T.Program
cnotProgram =
  T.Program
    [ T.Decl
        { T.declIdentifier = "main"
        , T.declType = T.TNonReversibleFunctionNoArg (T.TVec bitTy 2)
        , T.declClauses =
            [ T.FunClause
                { T.clauseParams = T.PNoArg
                , T.clauseRhs =
                    T.ELetExpr
                      ( T.PLeftExpr (list [T.PVar "q0", T.PVar "q1"])
                      , T.ELeftExpr (T.PQinit 2)
                      )
                      ( T.ELetExpr
                          ( T.PLeftExpr (list [T.PVar "b0", T.PVar "b1"])
                          , T.ELeftExpr (T.PBuiltin T.BMeasure (list [T.PVar "q0", T.PVar "q1"]))
                          )
                          ( T.ECase
                              (elist [T.PVar "b0", T.PVar "b1"])
                              [ (list [bit False, bit False], elist [bit False, bit False])
                              , (list [bit False, bit True], elist [bit False, bit True])
                              , (list [bit True, bit False], elist [bit True, bit True])
                              , (list [bit True, bit True], elist [bit True, bit False])
                              ]
                          )
                      )
                }
            ]
        }
    ]
  where
    bitTy = T.TPrim T.TBit
    bit b = T.PDataType (T.LitBit (Types.Bit b))
    list = foldr T.PCons T.PNil
    elist = T.ELeftExpr . list

cnotProgramHQP :: HQP.Program
cnotProgramHQP =
  [ HQP.Measure [0, 1]
  , HQP.Unitary (HQP.DirectSum (HQP.Id 1) (at1 1 0 HQP.X))
  ]

-- (b0, b1) -> (b0 XOR b1, b1)
-- main :: Bit[2]
-- main = 
--   let [q0, q1] = qinit 2
--       [b0, b1] = measure [q0, q1]
--   in case [b0, b1] of
--        [0, 0] -> [0, 0]
--        [0, 1] -> [1, 1]
--        [1, 0] -> [1, 0]
--        [1, 1] -> [0, 1]
flippedCnotProgram :: T.Program
flippedCnotProgram =
  T.Program
    [ T.Decl
        { T.declIdentifier = "main"
        , T.declType = T.TNonReversibleFunctionNoArg (T.TVec bitTy 2)
        , T.declClauses =
            [ T.FunClause
                { T.clauseParams = T.PNoArg
                , T.clauseRhs =
                    T.ELetExpr
                      ( T.PLeftExpr (list [T.PVar "q0", T.PVar "q1"])
                      , T.ELeftExpr (T.PQinit 2)
                      )
                      ( T.ELetExpr
                          ( T.PLeftExpr (list [T.PVar "b0", T.PVar "b1"])
                          , T.ELeftExpr (T.PBuiltin T.BMeasure (list [T.PVar "q0", T.PVar "q1"]))
                          )
                          ( T.ECase
                              (elist [T.PVar "b0", T.PVar "b1"])
                              [ (list [bit False, bit False], elist [bit False, bit False])
                              , (list [bit False, bit True], elist [bit True, bit True])
                              , (list [bit True, bit False], elist [bit True, bit False])
                              , (list [bit True, bit True], elist [bit False, bit True])
                              ]
                          )
                      )
                }
            ]
        }
    ]
  where
    bitTy = T.TPrim T.TBit
    bit b = T.PDataType (T.LitBit (Types.Bit b))
    list = foldr T.PCons T.PNil
    elist = T.ELeftExpr . list

-- main :: Bit
-- main = let [q] = qinit 1 in meas (uncall X q)
uncallXProgram :: T.Program
uncallXProgram =
  T.Program
    [ T.Decl
        { T.declIdentifier = "main"
        , T.declType = T.TNonReversibleFunctionNoArg (T.TPrim T.TBit)
        , T.declClauses =
            [ T.FunClause
                { T.clauseParams = T.PNoArg
                , T.clauseRhs =
                    T.ELetExpr
                      ( T.PLeftExpr (list [T.PVar "q"])
                      , T.ELeftExpr (T.PQinit 1)
                      )
                      (T.ELeftExpr (T.PBuiltin T.BMeas (T.PUncall "X" (T.PVar "q"))))
                }
            ]
        }
    ]
  where
    list = foldr T.PCons T.PNil

uncallXProgramHQP :: HQP.Program
uncallXProgramHQP =
  [ HQP.Unitary (HQP.Adjoint (at1 1 0 HQP.X))
  , HQP.Measure [0]
  ]

-- cycle (a, b, c) = (c, a, b)
-- main = let [a, b, c] = qinit 3; c' = X c; (x, y, z) = uncall cycle (a, b, c')
--        in measure [x, y, z]
uncallCycleProgram :: T.Program
uncallCycleProgram =
  T.Program
    [ T.Decl
        { T.declIdentifier = "main"
        , T.declType = T.TNonReversibleFunctionNoArg (T.TVec (T.TPrim T.TBit) 3)
        , T.declClauses =
            [ T.FunClause
                { T.clauseParams = T.PNoArg
                , T.clauseRhs =
                    T.ELetExpr
                      ( T.PLeftExpr (list [T.PVar "a", T.PVar "b", T.PVar "c"])
                      , T.ELeftExpr (T.PQinit 3)
                      )
                      ( T.ELetExpr
                          ( T.PLeftExpr (T.PVar "c'")
                          , T.ELeftExpr (T.PBuiltin T.BX (T.PVar "c"))
                          )
                          ( T.ELetExpr
                              ( T.PLeftExpr (T.PTuple [T.PVar "x", T.PVar "y", T.PVar "z"])
                              , T.ELeftExpr
                                  ( T.PUncall
                                      "cycle"
                                      (T.PTuple [T.PVar "a", T.PVar "b", T.PVar "c'"])
                                  )
                              )
                              ( T.ELeftExpr
                                  ( T.PBuiltin
                                      T.BMeasure
                                      (list [T.PVar "x", T.PVar "y", T.PVar "z"])
                                  )
                              )
                          )
                      )
                }
            ]
        }
    , T.Decl
        { T.declIdentifier = "cycle"
        , T.declType =
            T.TReversibleFunction (T.TTuple [q, q, q]) (T.TTuple [q, q, q])
        , T.declClauses =
            [ T.FunClause
                { T.clauseParams =
                    T.PLeftExpr (T.PTuple [T.PVar "a", T.PVar "b", T.PVar "c"])
                , T.clauseRhs =
                    T.ELeftExpr (T.PTuple [T.PVar "c", T.PVar "a", T.PVar "b"])
                }
            ]
        }
    ]
  where
    q = T.TPrim T.TQubit
    list = foldr T.PCons T.PNil

uncallCycleProgramHQP :: HQP.Program
uncallCycleProgramHQP =
  [ HQP.Unitary (at1 3 2 HQP.X)
  , HQP.Measure [1, 2, 0]
  ]

-- not b = case b of 0 -> 1; 1 -> 0
-- main = let [q] = qinit 1 in meas (lift not q)
liftNotProgram :: T.Program
liftNotProgram =
  T.Program
    [ T.Decl
        { T.declIdentifier = "main"
        , T.declType = T.TNonReversibleFunctionNoArg (T.TPrim T.TBit)
        , T.declClauses =
            [ T.FunClause
                { T.clauseParams = T.PNoArg
                , T.clauseRhs =
                    T.ELetExpr
                      ( T.PLeftExpr (list [T.PVar "q"])
                      , T.ELeftExpr (T.PQinit 1)
                      )
                      (T.ELeftExpr (T.PBuiltin T.BMeas (T.PLift "not" (T.PVar "q"))))
                }
            ]
        }
    , T.Decl
        { T.declIdentifier = "not"
        , T.declType = T.TReversibleFunction bitTy bitTy
        , T.declClauses =
            [ T.FunClause
                { T.clauseParams = T.PLeftExpr (T.PVar "b")
                , T.clauseRhs =
                    T.ECase
                      (T.ELeftExpr (T.PVar "b"))
                      [ (bit False, T.ELeftExpr (bit True))
                      , (bit True, T.ELeftExpr (bit False))
                      ]
                }
            ]
        }
    ]
  where
    bitTy = T.TPrim T.TBit
    bit b = T.PDataType (T.LitBit (Types.Bit b))
    list = foldr T.PCons T.PNil

liftNotProgramHQP :: HQP.Program
liftNotProgramHQP =
  [ HQP.Unitary (at1 1 0 HQP.X)
  , HQP.Measure [0]
  ]