# Compile
Lowers typed programs (`TypedAST`) to HQP (`HQP.QOp.Syntax.Program`) from [atpl25-pub](https://github.com/diku-dk/atpl25-pub).

| Module | Role |
|--------|------|
| `Compiler` | Public entry (`compile`); pick `main`’s RHS |
| `Compile.Error` | `CompileError` |
| `Compile.Monad` | `Comp` state, emit/flush, value helpers |
| `Compile.Helpers` | Decl map, gate placement (`at1`, `cxAt`, `dsSelect`) |
| `Compile.Lower` | Expression → HQP steps; user calls; bit-`case` → DirectSum |
| `Compile.Eval` | Statevector `evalProg` on compiled steps (`|0…0⟩`, fixed RNG) |

