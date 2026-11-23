# Proto QFun
This is a language heavily inspired by RFun, but with Quantum gates as a part of the language. 

## Running

Compile and evaluate a program (starts in the all-zero state):

```bash
cabal run proto-qfun -- example_programs/bell_pair_measure.qf
```

Prints measurement bits, e.g. `outcomes: 0 0`.

Dump the compiled HQP IR instead of running it:

```bash
cabal run proto-qfun -- --print example_programs/entaglement.qf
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
parseProtoQfun "test" "your code"
```
