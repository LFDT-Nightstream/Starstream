# Upstream typechecker rejection families

The source cases preserve the exact input bytes recorded by eleven original Rust typechecker tests.
Each observer checks the source against the upstream case and requires the original type-rejection code from its migration record.
KINK compares the phase and code returned by the native and KRS checkers.
These comparisons cover assignment and return types, call targets and argument constraints, unary operands, and integer literal ranges.
The original Rust tests passed on Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` with snapshot updates disabled.
Rendered diagnostic text and checked ASTs have their own observations. [Original source cases](../FLOW.toml) · [Peer flow](FLOW.toml)

From the Starstream KRS workspace, with the native oracle built and `KRS` set:

```sh
bun progress.ts run typecheck typecheck/kink/upstream/diagnostics compare --locked
```

The `unary_not_mismatch_error` case checks E0005 for `!42`. The checker classifies Boolean operand errors as unary errors while retaining E0007 for actual control-flow conditions.

## Positive checked facts

The next tranche can compare resolved declaration, expression, and binding types on the original arithmetic, radix, assignment, branch, and loop sources.
Those sources use ordinary functions.
The current native checked-program observer selects exported script functions, so the positive tranche needs a projection for ordinary helpers before it can compare those exact inputs. [Native checked-program observer](../../native-typed-ast.rs)
