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
    , testCase "entaglement.tl" $ do
        source <- readFile "example_programs/entaglement.tl"
        case parseTensorLang "example_programs/entaglement.tl" source of
          Left err -> assertFailure err
          Right prog -> prog @?= entanglementExpected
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

entanglementExpected :: Program
entanglementExpected =
  Program
    [ Decl
        { declIdentifier = "main"
        , declType = TNonReversibleFunctionNoArg (TConstructor "Program")
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs = EApp "createGHZ" (PParen (EApp "qinit" (PLit 2)))
                }
            ]
        }
    , Decl
        { declIdentifier = "createGHZ"
        , declType = TReversibleFunction (TVec (TConstructor "Qubit") 2) (TVec (TConstructor "Qubit") 2)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PCons (PVar "q0") (PCons (PVar "q1") PNil))
                , clauseRhs =
                    ELet
                      [ ( PLeftExpr (PVar "q0'")
                        , EApp "H" (PVar "q0")
                        )
                      ]
                      (EApp "CNOT" (PCons (PVar "q0'") (PCons (PVar "q1") PNil)))
                }
            ]
        }
    ]
