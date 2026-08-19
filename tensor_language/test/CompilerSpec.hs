module Main (main) where

import AST
import Compiler (compile)
import qualified HQP.QOp.Syntax as HQP
import Parser (parseTensorLang)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import TypeChecker (typeCheck)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Compiler"
    [ testCase "quantumTeleport and quantumTeleport2 compile to the same HQP" $ do
        let path = "example_programs/quantum_teleportation.tl"
        src <- readFile path
        case parseTensorLang path src of
          Left err -> assertFailure err
          Right prog -> do
            nested <- compileEntry "quantumTeleport" prog
            listed <- compileEntry "quantumTeleport2" prog
            nested @?= listed
    ]

-- | Compile the program given quantum teleport function name. 
compileEntry :: String -> Program -> IO HQP.Program
compileEntry name prog =
  case typeCheck (setMain name prog) of
    Left err -> assertFailure ("typecheck " ++ name ++ ": " ++ show err)
    Right typed ->
      case compile typed of
        Left err -> assertFailure ("compile " ++ name ++ ": " ++ show err)
        Right hqp -> pure hqp

-- | Set the main entry point to the given quantum teleport function.
setMain :: String -> AST.Program -> AST.Program
setMain name (Program decls) = Program (map fixDecl decls)
  where
    fixDecl d
      | declIdentifier d == "main" =
          d
            { declClauses =
                [ FunClause
                    { clauseParams = PNoArg
                    , clauseRhs = ELeftExpr (PName name)
                    }
                ]
            }
      | otherwise = d
