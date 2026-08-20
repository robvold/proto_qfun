# Tensor Language
This is a language heavily inspired by RFun, but with Quantum gates as a part of the language. 

## Running

Compile and evaluate a program (starts in the all-zero state):

```bash
cabal run tensor-language -- example_programs/bell_pair_measure.tl
```

Prints measurement bits, e.g. `outcomes: 0 0`.

Dump the compiled HQP IR instead of running it:

```bash
cabal run tensor-language -- --print example_programs/entaglement.tl
```

Run all example programs (eval):

```shell
./scripts/run_example_programs.sh
```

Run tests:

```shell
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
