module Main (main) where

import AST
import Compile.Eval
  ( defaultRng,
    evalOutcomes,
    evalProgramWith,
  )
import Compiler (compile)
import qualified HQP.QOp.Syntax as HQP
import Parser (parseTensorLang)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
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
    , testCase "Bell pair: measured bits are correlated" $ do
        hqp <- compileFile "example_programs/bell_pair_measure.tl"
        -- Measure [0,1] → outcomes newest-first [b0, b1]
        mapM_ (assertBell hqp) [defaultRng, 0.0 : defaultRng, 0.9 : defaultRng]
    , testCase "feed-forward: second bit equals the first" $ do
        hqp <- compileFile "example_programs/measurement_feedforward.tl"
        -- Measure [0] then Measure [1] → outcomes [b1, b0]
        mapM_ (assertFeedForward hqp) [defaultRng, 0.0 : defaultRng, 0.9 : defaultRng]
    , testCase "teleport |000⟩: Alice's two bits are measured" $ do
        hqp <- compileFile "example_programs/quantum_teleportation.tl"
        mapM_
          (assertTwoBits hqp)
          [defaultRng, 0.0 : 0.0 : defaultRng, 0.9 : 0.9 : defaultRng]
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
  case parseTensorLang path src of
    Left err -> assertFailure err
    Right prog ->
      case typeCheck prog of
        Left err -> assertFailure ("typecheck: " ++ show err)
        Right typed ->
          case compile typed of
            Left err -> assertFailure ("compile: " ++ show err)
            Right hqp -> pure hqp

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
