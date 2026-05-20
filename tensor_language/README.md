# Tensor Language
This is a language heavily inspired by RFun, but with Quantum gates as  a part of the language. 

## Running:
``` bash
cabal run tensor-language -- example_programs/basic_q_operatiors.tl
```

## Debugging
``` bash
cabal repl
parseTensorLang "test" "I 42"
```

## Possible features to the language:
- New array-type to encase qubits and bits, that all functions working on (qu)bits work with instead of working with (qu)bits
- piping and tensor syntax to simplify circuit/function description
