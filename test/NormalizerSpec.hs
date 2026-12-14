module Main (main) where

import AST
import Normalize.Normalizer (normalize)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Normalizer"
    [ testGroup
        "Cases"
        [ testCase "binary bit case is already core" $
            case normalize binaryBitCaseProgram of
              Left err -> assertFailure ("normalize: " ++ show err)
              Right prog -> prog @?= binaryBitCaseExpected
        , testCase "binary bit case reorders arms to 0 then 1" $
            case normalize binaryBitCaseFlippedProgram of
              Left err -> assertFailure ("normalize: " ++ show err)
              Right prog -> prog @?= binaryBitCaseExpected
        , testCase "list bit table becomes let plus nested 1-bit cases" $
            case normalize listBitTableProgram of
              Left err -> assertFailure ("normalize: " ++ show err)
              Right prog -> prog @?= listBitTableExpected
        , testCase "mixed lit and var binds the bit and leaves the var" $
            case normalize mixedLitVarProgram of
              Left err -> assertFailure ("normalize: " ++ show err)
              Right prog -> prog @?= mixedLitVarExpected
        ]
    , testGroup
        "Lets"
        [ testCase "multi-binding let flattens to nested single bindings" $
            case normalize multiBindingLetProgram of
              Left err -> assertFailure ("normalize: " ++ show err)
              Right prog -> prog @?= multiBindingLetExpected
        ]
    , testGroup
        "Declarations"
        [ testCase "multi-clause merge becomes one clause with fresh arg and case" $
            case normalize multiClauseProgram of
              Left err -> assertFailure ("normalize: " ++ show err)
              Right prog -> prog @?= multiClauseExpected
        ]
    ]


binaryBitCaseProgram :: Program
binaryBitCaseProgram =
  Program
    [ Decl
        { declIdentifier = "main"
        , declType = TNonReversibleFunctionNoArg (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "b"))
                      [ (PBitLit 0, ELeftExpr (PBitLit 0))
                      , (PBitLit 1, ELeftExpr (PBitLit 1))
                      ]
                }
            ]
        }
    ]

binaryBitCaseFlippedProgram :: Program
binaryBitCaseFlippedProgram =
  Program
    [ Decl
        { declIdentifier = "main"
        , declType = TNonReversibleFunctionNoArg (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "b"))
                      [ (PBitLit 1, ELeftExpr (PBitLit 1))
                      , (PBitLit 0, ELeftExpr (PBitLit 0))
                      ]
                }
            ]
        }
    ]

binaryBitCaseExpected :: Program
binaryBitCaseExpected = binaryBitCaseProgram

listBitTableProgram :: Program
listBitTableProgram =
  Program
    [ Decl
        { declIdentifier = "main"
        , declType = TNonReversibleFunctionNoArg (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "b"))
                      [ (listLeftExpr [PBitLit 0, PBitLit 0], ELeftExpr (PBitLit 0))
                      , (listLeftExpr [PBitLit 0, PBitLit 1], ELeftExpr (PBitLit 1))
                      , (listLeftExpr [PBitLit 1, PBitLit 0], ELeftExpr (PBitLit 2))
                      , (listLeftExpr [PBitLit 1, PBitLit 1], ELeftExpr (PBitLit 3))
                      ]
                }
            ]
        }
    ]

listBitTableExpected :: Program
listBitTableExpected =
  Program
    [ Decl
        { declIdentifier = "main"
        , declType = TNonReversibleFunctionNoArg (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs =
                    ELet
                      [ ( listLeftExpr [PName "#0", PName "#1"]
                        , ELeftExpr (PName "b")
                        )
                      ]
                      ( ECase
                          (ELeftExpr (PName "#0"))
                          [ ( PBitLit 0
                            , ECase
                                (ELeftExpr (PName "#1"))
                                [ (PBitLit 0, ELeftExpr (PBitLit 0))
                                , (PBitLit 1, ELeftExpr (PBitLit 1))
                                ]
                            )
                          , ( PBitLit 1
                            , ECase
                                (ELeftExpr (PName "#1"))
                                [ (PBitLit 0, ELeftExpr (PBitLit 2))
                                , (PBitLit 1, ELeftExpr (PBitLit 3))
                                ]
                            )
                          ]
                      )
                }
            ]
        }
    ]

mixedLitVarProgram :: Program
mixedLitVarProgram =
  Program
    [ Decl
        { declIdentifier = "main"
        , declType = TNonReversibleFunctionNoArg (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "pair"))
                      [ (PTuple [PBitLit 0, PName "q"], ELeftExpr (PBitLit 0))
                      , (PTuple [PBitLit 1, PName "q"], ELeftExpr (PBitLit 1))
                      ]
                }
            ]
        }
    ]

mixedLitVarExpected :: Program
mixedLitVarExpected =
  Program
    [ Decl
        { declIdentifier = "main"
        , declType = TNonReversibleFunctionNoArg (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs =
                    ELet
                      [ ( PTuple [PName "#0", PName "q"]
                        , ELeftExpr (PName "pair")
                        )
                      ]
                      ( ECase
                          (ELeftExpr (PName "#0"))
                          [ (PBitLit 0, ELeftExpr (PBitLit 0))
                          , (PBitLit 1, ELeftExpr (PBitLit 1))
                          ]
                      )
                }
            ]
        }
    ]


multiBindingLetProgram :: Program
multiBindingLetProgram =
  Program
    [ Decl
        { declIdentifier = "main"
        , declType = TNonReversibleFunctionNoArg (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs =
                    ELet
                      [ (PName "a", ELeftExpr (PBitLit 0))
                      , (PName "b", ELeftExpr (PBitLit 1))
                      ]
                      (ELeftExpr (PName "a"))
                }
            ]
        }
    ]

multiBindingLetExpected :: Program
multiBindingLetExpected =
  Program
    [ Decl
        { declIdentifier = "main"
        , declType = TNonReversibleFunctionNoArg (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PNoArg
                , clauseRhs =
                    ELet
                      [(PName "a", ELeftExpr (PBitLit 0))]
                      ( ELet
                          [(PName "b", ELeftExpr (PBitLit 1))]
                          (ELeftExpr (PName "a"))
                      )
                }
            ]
        }
    ]


multiClauseProgram :: Program
multiClauseProgram =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TPrim TBit) (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PBitLit 0)
                , clauseRhs = ELeftExpr (PBitLit 1)
                }
            , FunClause
                { clauseParams = PLeftExpr (PBitLit 1)
                , clauseRhs = ELeftExpr (PBitLit 0)
                }
            ]
        }
    ]

multiClauseExpected :: Program
multiClauseExpected =
  Program
    [ Decl
        { declIdentifier = "f"
        , declType = TReversibleFunction (TPrim TBit) (TPrim TBit)
        , declClauses =
            [ FunClause
                { clauseParams = PLeftExpr (PName "#0")
                , clauseRhs =
                    ECase
                      (ELeftExpr (PName "#0"))
                      [ (PBitLit 0, ELeftExpr (PBitLit 1))
                      , (PBitLit 1, ELeftExpr (PBitLit 0))
                      ]
                }
            ]
        }
    ]
