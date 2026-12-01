module Main (main) where

import AST
import Parser (parseProtoQfun)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Parser"
    [ testCase "bell_pair_measure.qf" $ do
        source <- readFile "example_programs/bell_pair_measure.qf"
        case parseProtoQfun "example_programs/bell_pair_measure.qf" source of
          Left err -> assertFailure err
          Right prog -> prog @?= bellPairMeasureExpected
    , testCase "entaglement.qf" $ do
        source <- readFile "example_programs/entaglement.qf"
        case parseProtoQfun "example_programs/entaglement.qf" source of
          Left err -> assertFailure err
          Right prog -> prog @?= entanglementExpected
    , testCase "Qubit[-1] does not parse" $
        case parseProtoQfun "neg-size.qf" "f :: Qubit[-1]\nf = qinit 1\n" of
          Left _ -> pure ()
          Right prog -> assertFailure ("expected parse error, got: " ++ show prog)
    , testCase "qinit -1 does not parse" $
        case parseProtoQfun "neg-qinit.qf" "f :: Qubit[1]\nf = qinit -1\n" of
          Left _ -> pure ()
          Right prog -> assertFailure ("expected parse error, got: " ++ show prog)
    , testCase "let pattern 0 does not parse" $
        case parseProtoQfun "let-lit.qf" "f :: Bit <-> Bit\nf b = let 0 = b in b\n" of
          Left _ -> pure ()
          Right prog -> assertFailure ("expected parse error, got: " ++ show prog)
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
                        , ELeftExpr (PQinit 2)
                        )
                      , ( PName "q0'"
                        , ELeftExpr (PApply (CName "H") (PName "q0"))
                        )
                      , ( PName "q'"
                        , ELeftExpr (PApply (CName "CNOT") (PCons (PName "q0'") (PCons (PName "q1") PNil)))
                        )
                      ]
                      (ELeftExpr (PApply (CName "measure") (PName "q'")))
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
                          (CName "createGHZ")
                          (PQinit 2)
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
                        , ELeftExpr (PApply (CName "H") (PName "q0"))
                        )
                      ]
                      (ELeftExpr (PApply (CName "CNOT") (PCons (PName "q0'") (PCons (PName "q1") PNil))))
                }
            ]
        }
    ]
