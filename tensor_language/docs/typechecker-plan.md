# Typechecker plan

Living plan for the tensor language typechecker / elaborator. Update this file when decisions change.

## Decisions (locked)

| Decision | Choice |
|----------|--------|
| Peano numbers | **Only** as `LitNat` / `Nat` (`Z`, `S`) in TypedAST. **No** constructor apply node on typed `LeftExpr` for `S`/`Z`. Surface `PLitUnresolved` / Peano-shaped syntax elaborates by folding into `LitNat`. |
| Unresolved surface forms | Resolve in the typechecker/elaborator, not the parser: `PName`, `PLitUnresolved`, `PApply`. |
| Gates vs data | Uppercase names like `H`, `CNOT` are **functions**, not data constructors. |
| Apps in patterns | Constructor/data only (for Peano: fold to `LitNat`). No function apps as patterns. |
| `typeCheck` API (target) | `AST.Program -> Either TypeError TypedAST.Program` (surface-only return is fine until elaboration lands). |
| Unit `()` | Not in the language for now. |
| Apply args | Left-expr style (no `f (let …)`); RFun-like. |

## Goals (from TypeChecker comments + design)

1. **Signature ↔ clause patterns** — tuples; sized lists (`TVec` length); vars.
2. **Type consistency** — bodies agree with signatures; calls have correct arg/result types.
3. **Linearity** — live/killed (RFun-style); linear use of qubits / qubit vectors.
4. **`qinit` (and similar)** — only in non-reversible functions.
5. **Cases** — exhaustiveness/orthogonality where required; **no** pattern match on qubits / qubit lists.
6. **Elaboration** — build TypedAST with resolved names/lits/apps.
7. **Forward references** — decl map collected before checking bodies.

Out of scope early on: formal soundness proof, full ancilla story, user-defined `data` types.

## TypedAST notes

- Peano: `PDataType (LitNat n)` (and nested `S` encoded inside `Nat`), not `PApplyConstructor`.
- Prefer collapsing duplicate `TypeExpr` / `FunctionTypeExpression` between `AST` and `TypedAST` after the TC works (see TODO in `TypedAST.hs`).
- Function application in expression position: `EAppFunction` / `EAppFunctionNoArg`. List cells that are apps are elaborated at the expression layer or via whatever TypedAST allows without a Peano constructor node on `LeftExpr`.

## Phases

### Phase 0 — Scaffold

- Introduce the small module split (below).
- Shared monad, errors, decl env.
- Builtins stub table (`H`, `CNOT`, `qinit`, `measure`, `meas`, `I`, `X`, …).
- Focused unit tests per phase; don’t require all example `.tl` files green until phase 2–3.

### Phase 1 — Patterns + signatures

- Extend current clause-param checking:
  - `TVec` / `PCons` / `PNil` / `TPolymorphicVec` (length `n` / `n-1`).
  - Tuples (already started).
  - `PLitUnresolved` at `TBit` / `TNat`.
  - Reject function `PApply` in patterns; fold Peano surface forms into `LitNat` when elaborating.
- API may still return surface `Program` until phase 2.

### Phase 2 — Elaborate → TypedAST

- Walk RHS: `let`, `case`, left-exprs / apps.
- Resolve:
  - `PName` → `PVar` or `EAppFunctionNoArg`
  - `PLitUnresolved` → `LitNat` or `LitBit` (expected type / heuristics)
  - `PApply` → `EAppFunction` (or Peano fold to `LitNat` when applicable)
- Let bindings: type RHS then bind pattern (no placeholder `TProgram` types long-term).
- Output: `TypedAST.Program`.

### Phase 3 — Check expressions

- Bidirectional check with expected types (signature, let, call args).
- Lookup user decl or builtin; check argument type; produce result type.
- Reversible bodies: forbid non-reversible calls (`qinit`, `measure`, …).
- Sized vectors: enforce length discipline where required for `<->`.

### Phase 4 — Linearity

- Consume linear vars on use; error on double use or unused at end of clause.
- Decide non-linear set explicitly (`Bit`, `Nat`, `Program`, …).

### Phase 5 — Case coverage

- Check arm patterns against scrutinee type.
- Forbid matching on `Qubit` / `Qubit[n]`.
- Exhaustiveness/orthogonality starting with `Bit`; extend to `Nat` as needed.

### Phase 6 — Polish

- Better errors; optional source positions.
- Deduplicate AST/TypedAST types.
- Thesis note on soundness (not a hard code gate).

**Order for example programs:** 0 → 1 → 2 → 3 → 4 → 5 → 6.

## Module split (fewer files)

Four modules total (façade + three). Merge further only if a file stays tiny; split `Check` later if it exceeds ~500 lines.

```text
src/
  TypeChecker.hs           -- public typeCheck; thin orchestration only
  TypeCheck/
    Monad.hs               -- TCState, TypeError, TC, runTC, throwTC
    Elaborate.hs           -- AST → TypedAST (resolve names, lits, apps; Peano → LitNat)
    Check.hs               -- patterns, expression typing, calls, linearity, (later) coverage
```

| Module | Responsibility |
|--------|----------------|
| `TypeChecker` | `typeCheck`; wire phases; re-exports if useful |
| `TypeCheck.Monad` | State, errors, runners |
| `TypeCheck.Elaborate` | Unresolved surface → TypedAST terms |
| `TypeCheck.Check` | Signature/patterns, synth/check expr, builtins lookup, live/killed, case rules |

**Builtins:** start as a table inside `Check.hs` (or a small function in `Monad.hs`). Extract `TypeCheck/Builtins.hs` only if the table + helpers get large.

**Coverage:** implement inside `Check.hs` first; extract only if the pattern-matrix code dominates the file.

## Design rules (short)

1. Parser stays dumb; elaborator/TC resolves ambiguity.
2. Peano in TypedAST = `LitNat` only.
3. Simplest check that matches the phase; don’t add a third IR.
4. Prefer one pass check+elab where it stays clear.

## Current status (update as you go)

- [x] Surface AST + parser aligned
- [x] Rename-only TC compiles against current AST (clause patterns: tuples/lits; lists “not yet”)
- [ ] Phase 0 module split
- [ ] Phase 1 `TVec` patterns
- [ ] Phase 2 elaboration to TypedAST
- [ ] Phases 3–6

## Related files

- `src/TypeChecker.hs` — current checker + design comments
- `src/AST.hs` — surface (unresolved) AST
- `src/TypedAST.hs` — elaborated AST
- `test/TypeCheckerSpec.hs` — example-program smoke tests
