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