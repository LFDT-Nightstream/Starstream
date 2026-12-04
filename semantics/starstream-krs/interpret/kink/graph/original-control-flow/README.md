# Runtime observations for two original control-flow fixtures

These cases reuse the exact source bytes of `error.star` and `while_simple.star` at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The KRS generator checks the live sources against the pinned bytes before generating the checked graphs.
The native peer reads the corresponding archived Core WebAssembly and executes it in Wasmtime.
It discards the trailing, non-executable component metadata from the snapshot's textual representation.
Every function import resolves to a trapping stub.

| Original source and export | Invocation | Observation |
| --- | --- | --- |
| `error.star`, `assert_small` | 0 and 9 | Returns Unit |
| `error.star`, `assert_small` | 10 and 255 | Explicit error traps |
| `while_simple.star`, `main` | No arguments | Loop terminates and the script returns Unit |

The Wasmtime adapter maps its explicit unreachable trap for `assert_small` to the interpreter's `explicit-error` outcome.
Other failures, including fuel exhaustion, fail the adapter.
The KRS coverage run for the original loop records eleven `evaluate-while-test` applications, ten `execute-while-body` applications, and one `leave-while` application.
The native comparison observes termination and the Unit result.
The required KINK check compares the ordinary KRS run with Wasmtime.
The default definition comparison leaves the generated end predicate undecided for these cases on this definition.
These are execution observations of the original snapshot fixtures.
The original native selectors assert their complete textual snapshots.

Run from `semantics/starstream-krs` with `KRS` set and `wasmtime` available.
Set `STARSTREAM_WASMTIME` to use a different executable path.

```sh
leaf=interpret/kink/graph/original-control-flow
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 1
"$KRS" kink query --corpus "$leaf" --full --no-explain --locked
"$KRS" run --package starstream-interpret --definition run \
  --case "$leaf/cases/while-main.toml" --coverage --output json
```
