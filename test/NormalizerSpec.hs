module Main (main) where

import Normalize.Normalizer (normalize)
import Test.Tasty (TestTree, defaultMain, testGroup)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Normalizer"
    [ testGroup "Cases" []
    , testGroup "Lets" []
    , testGroup "Declarations" []
    ]
