import Compile.Eval
  ( defaultRng,
    evalOutcomes,
    evalProgram,
    evalProgramWith,
  )
import Compiler (compile)
import Data.List (isInfixOf, isPrefixOf)
import qualified HQP.QOp.Syntax as HQP
import Normalize.Normalizer (normalize)
import Parser (parseProtoQfun)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import TypeChecker (typeCheck)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Integration"
    [ testGroup
        "Deutsch-Jozsa"
        [ testCase "balanced oracle measures 10" $ do
            outcomes <- evalFile "example_programs/deutschJozsa.qf"
            outcomes @?= [True, False]
        , testCase "constant oracle measures 00" $ do
            let path = "example_programs/deutschJozsa.qf"
            src <- readFile path
            assertBool
              "expected deutschJozsa.qf to call oracleBalanced"
              ("= oracleBalanced" `isInfixOf` src)
            outcomes <-
              evalSource
                path
                (replaceOnce "= oracleBalanced" "= oracleConst0" src)
            outcomes @?= [False, False]
        ]
    , testGroup
        "Example programs"
        [ testCase "Bell pair bits are correlated" $ do
            hqp <- compileFile "example_programs/bell_pair_measure.qf"
            mapM_ (assertBell hqp) [defaultRng, 0.0 : defaultRng, 0.9 : defaultRng]
        , testCase "feed-forward bits are equal" $ do
            hqp <- compileFile "example_programs/measurement_feedforward.qf"
            mapM_
              (assertEqualBits hqp)
              [defaultRng, 0.0 : defaultRng, 0.9 : defaultRng]
        , testCase "teleport |000> measures two bits" $ do
            hqp <- compileFile "example_programs/quantum_teleportation.qf"
            mapM_
              (assertOutcomeCount hqp 2)
              [defaultRng, 0.0 : 0.0 : defaultRng, 0.9 : 0.9 : defaultRng]
        , testCase "Toffoli on |110> measures 111" $ do
            outcomes <- evalFile "example_programs/toffoli.qf"
            outcomes @?= [True, True, True]
        , testCase "swap after X on the first qubit measures 01" $ do
            outcomes <- evalFile "example_programs/swap.qf"
            outcomes @?= [False, True]
        , testCase "case-arm lets measure one bit" $ do
            hqp <- compileFile "example_programs/case_arm_let.qf"
            mapM_
              (assertOutcomeCount hqp 1)
              [defaultRng, 0.0 : defaultRng, 0.9 : defaultRng]
        , testCase "entanglement compiles and evaluates" $ do
            outcomes <- evalFile "example_programs/entaglement.qf"
            outcomes @?= []
        , testCase "on_first_two compiles and evaluates" $ do
            outcomes <- evalFile "example_programs/on_first_two.qf"
            outcomes @?= []
        ]
    , testGroup
        "Example programs without files"
        [ testCase "2d list: measure one row, return bits and leftover qubits" $ do
            outcomes <-
              evalSource
                "nested-row-measure.qf"
                ( unlines
                    [ "main :: (Bit[2], Qubit[2])"
                    , "main ="
                    , "  let [q0, q1, q2, q3] = qinit 4"
                    , "      q0' = X q0"
                    , "  in measureRow [[q0', q1], [q2, q3]]"
                    , ""
                    , "measureRow :: Qubit[2][2] -> (Bit[2], Qubit[2])"
                    , "measureRow [row0, row1] = (measure row0, row1)"
                    ]
                )
            outcomes @?= [True, False]
        , testCase "mixed nested array: measure one cell, return bits and leftover cells" $ do
            outcomes <-
              evalSource
                "nested-mixed-grid.qf"
                ( unlines
                    [ "main :: ((Bit[2], Bit), (Qubit[2], Bit), (Qubit[2], Bit)[2])"
                    , "main ="
                    , "  let [a0, a1, b0, b1, c0, c1, d0, d1, m0, m1, m2, m3] = qinit 12"
                    , "      a0' = X a0"
                    , "      [mb0, mb1, mb2, mb3] = measure [m0, m1, m2, m3]"
                    , "  in measureFirst [[([a0', a1], mb0), ([b0, b1], mb1)], [([c0, c1], mb2), ([d0, d1], mb3)]]"
                    , ""
                    , "measureFirst :: (Qubit[2], Bit)[2][2] -> ((Bit[2], Bit), (Qubit[2], Bit), (Qubit[2], Bit)[2])"
                    , "measureFirst [[cell0, cell1], row1] = (measureCell cell0, cell1, row1)"
                    , ""
                    , "measureCell :: (Qubit[2], Bit) -> (Bit[2], Bit)"
                    , "measureCell (qs, b) = (measure qs, b)"
                    ]
                )
            outcomes @?= [True, False, False, False, False, False]
        ]
    ]

-- | Parse, normalize, typecheck, compile, and evaluate a .qf file.
evalFile :: FilePath -> IO [Bool]
evalFile path = do
  src <- readFile path
  evalSource path src

-- | Same pipeline as evalFile, on source text that may differ from the file.
evalSource :: FilePath -> String -> IO [Bool]
evalSource path src = do
  hqp <- compileSource path src
  case hqp of
    [] -> pure []
    _ ->
      case evalProgram hqp of
        Left err -> assertFailure ("eval: " ++ err)
        Right result -> pure (evalOutcomes result)

compileFile :: FilePath -> IO HQP.Program
compileFile path = do
  src <- readFile path
  compileSource path src

-- | Match the exe pipeline: parse, normalize, typecheck, then compile.
compileSource :: FilePath -> String -> IO HQP.Program
compileSource path src =
  case parseProtoQfun path src of
    Left err -> assertFailure err
    Right prog ->
      case normalize prog of
        Left err -> assertFailure ("normalize: " ++ show err)
        Right norm ->
          case typeCheck norm of
            Left err -> assertFailure ("typecheck: " ++ show err)
            Right typed ->
              case compile typed of
                Left err -> assertFailure ("compile: " ++ show err)
                Right hqp -> pure hqp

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

assertEqualBits :: HQP.Program -> [Double] -> IO ()
assertEqualBits hqp rng =
  case evalProgramWith rng hqp of
    Left err -> assertFailure ("eval: " ++ err)
    Right result ->
      case evalOutcomes result of
        [b0, b1] ->
          assertBool ("bits differ: " ++ show (b0, b1)) (b0 == b1)
        other ->
          assertFailure ("expected 2 bits, got " ++ show other)

assertOutcomeCount :: HQP.Program -> Int -> [Double] -> IO ()
assertOutcomeCount hqp n rng =
  case evalProgramWith rng hqp of
    Left err -> assertFailure ("eval: " ++ err)
    Right result ->
      length (evalOutcomes result) @?= n

-- | Replace the first occurrence of old with new. Used to switch the oracles.
replaceOnce :: String -> String -> String -> String
replaceOnce old new = go
  where
    go [] = []
    go s@(c : cs)
      | old `isPrefixOf` s = new ++ drop (length old) s
      | otherwise = c : go cs
