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
        , declType = TNonReversibleFunctionNoArg (TVec (TPrim TBit) 2)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs = ELeftExpr (PName "bellPairMeasure")
                }
            ]
        }
    , Decl
        { declIdentifier = "bellPairMeasure"
        , declType = TNonReversibleFunctionNoArg (TVec (TPrim TBit) 2)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs =
                    ELet
                      [ ( PCons (PName "q0") (PCons (PName "q1") PNil)
                        , ELeftExpr (PApply "qinit" (PLitUnresolved 2))
                        )
                      , ( PName "q0'"
                        , ELeftExpr (PApply "H" (PName "q0"))
                        )
                      , ( PName "q'"
                        , ELeftExpr (PApply "CNOT" (PCons (PName "q0'") (PCons (PName "q1") PNil)))
                        )
                      ]
                      (ELeftExpr (PApply "measure" (PName "q'")))
                }
            ]
        }
    ]

entanglementExpected :: Program
entanglementExpected =
  Program
    [ Decl
        { declIdentifier = "main"
        , declType = TNonReversibleFunctionNoArg (TVec (TPrim TQubit) 2)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs =
                    ELeftExpr
                      ( PApply
                          "createGHZ"
                          (PApply "qinit" (PLitUnresolved 2))
                      )
                }
            ]
        }
    , Decl
        { declIdentifier = "createGHZ"
        , declType = TReversibleFunction (TVec (TPrim TQubit) 2) (TVec (TPrim TQubit) 2)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PCons (PName "q0") (PCons (PName "q1") PNil))
                , clauseRhs =
                    ELet
                      [ ( PName "q0'"
                        , ELeftExpr (PApply "H" (PName "q0"))
                        )
                      ]
                      (ELeftExpr (PApply "CNOT" (PCons (PName "q0'") (PCons (PName "q1") PNil))))
                }
            ]
        }
    ]
