module Main (main) where

import AST
import Data.List (isInfixOf)
import Parser (parseTensorLang)
import System.Directory (listDirectory)
import System.FilePath ((</>), takeExtension)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)
import TypeCheck.Monad (TypeError (..))
import TypeChecker (typeCheck)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "TypeChecker"
    [ testGroup
        "Phase 1 patterns"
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
              Left (FunctionArgumentTypeError msg) ->
                assertBool ("unexpected message: " ++ msg) ("wrong length" `isInfixOf` msg || "cons pattern" `isInfixOf` msg)
              Left err -> assertFailure ("expected FunctionArgumentTypeError, got: " ++ show err)
              Right _ -> assertFailure "expected type error for wrong-length list pattern"
        ]
    , testCase "example programs typecheck" $
        mapM_ checkExample . filter isSupportedExample . filter ((== ".tl") . takeExtension)
          =<< listDirectory "example_programs"
    ]

-- TypedAST LeftExpr cannot hold apps; examples with apps inside lists/tuples
-- need expr-layer desugar (see TypedAST notes in docs/typechecker-plan.md).
elabUnsupportedExamples :: [FilePath]
elabUnsupportedExamples =
  [ "possible_syntactic_suggar.tl"
  , "measurement_feedforward.tl"
  , "quantum_teleportation.tl"
  ]

isSupportedExample :: FilePath -> Bool
isSupportedExample fname = fname `notElem` elabUnsupportedExamples

qubit :: TypeExpr
qubit = TPrim TQubit

-- f :: Qubit[3] <-> Qubit[3]
-- f [q0, q1, q2] = q0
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

checkExample :: FilePath -> IO ()
checkExample fname = do
  let path = "example_programs" </> fname
  source <- readFile path
  case parseTensorLang path source of
    Left err -> assertFailure ("parse " ++ path ++ ": " ++ err)
    Right prog ->
      case typeCheck prog of
        Left err -> assertFailure ("typecheck " ++ path ++ ": " ++ show err)
        Right _ -> pure ()
