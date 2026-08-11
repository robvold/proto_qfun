# Compile
Lowers typed programs (`TypedAST`) to HQP (`HQP.QOp.Syntax.Program`) from [atpl25-pub](https://github.com/diku-dk/atpl25-pub).

| Module | Role |
|--------|------|
| `Compiler` | Public entry (`compile`) |
| `Compile.Error` | `CompileError` |
| `Compile.Monad` | `Comp` state, emit/flush, value helpers |
| `Compile.Helpers` | Decl map, gate placement (`at1`, `cxAt`) |
| `Compile.Inline` | Resolve `main`, inline nullary calls |
| `Compile.Lower` | Straight-line expression → HQP steps; call user fns with args |

