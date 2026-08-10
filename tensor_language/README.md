# Tensor Language
This is a language heavily inspired by RFun, but with Quantum gates as a part of the language. 

## Running:
``` bash
cabal run tensor-language -- example_programs/entaglement.tl
```
Running script to test all example programs:
``` shell
./scripts/run_example_programs.sh
```
Running tests:
``` shell
cabal test
```

## Debugging
``` bash
cabal repl
parseTensorLang "test" "your code"
```

## TODO:
- Clean up parser

## Possible features to the language:
- New array-type to encase qubits and bits, that all functions working on (qu)bits work with instead of working with (qu)bits
- piping and tensor syntax to simplify circuit/function description


### Notes on partial function application for my language
A possible way to have partial function application is to have the functions as ancilla. Or maybe use a helper function. 
``` haskell
f :: a -> b -> c  
(f y) . g  x -- Partial application.  
Let f’ = f y In g f’ x 
G :: (a -> b -> c) -> a <-> b
```