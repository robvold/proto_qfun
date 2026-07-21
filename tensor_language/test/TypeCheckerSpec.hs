module Main (main) where

import Parser (parseTensorLang)
import System.Directory (listDirectory)
import System.FilePath ((</>), takeExtension)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase)
import TypeChecker (typeCheck)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "TypeChecker"
    [ testCase "example programs typecheck" $
        mapM_ checkExample . filter ((== ".tl") . takeExtension)
          =<< listDirectory "example_programs"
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
