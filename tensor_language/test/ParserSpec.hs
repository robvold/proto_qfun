module Main (main) where

import AST
import Parser (parseTensorLang)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Parser"
    [ testCase "bell_pair_measure.tl" $ do
        source <- readFile "example_programs/bell_pair_measure.tl"
        case parseTensorLang "example_programs/bell_pair_measure.tl" source of
          Left err -> assertFailure err
          Right prog -> prog @?= bellPairMeasureExpected
    ]

bellPairMeasureExpected :: Program
bellPairMeasureExpected =
  Program
    [ Decl
        { declIdentifier = "main"
        , declType = TNonReversibleFunctionNoArg (TConstructor "Program")
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs = ELeftExpr (PVar "bellPairMeasure")
                }
            ]
        }
    , Decl
        { declIdentifier = "bellPairMeasure"
        , declType = TNonReversibleFunctionNoArg (TVec (TConstructor "Bit") 2)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs =
                    ELet
                      [ ( PLeftExpr (PCons (PVar "q0") (PCons (PVar "q1") PNil))
                        , EApp "qinit" (PLit 2)
                        )
                      , ( PLeftExpr (PVar "q0'")
                        , EApp "H" (PVar "q0")
                        )
                      , ( PLeftExpr (PVar "q'")
                        , EApp "CNOT" (PCons (PVar "q0'") (PCons (PVar "q1") PNil))
                        )
                      ]
                      (EApp "measure" (PVar "q'"))
                }
            ]
        }
    ]
