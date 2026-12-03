# Effect handler binder names

Two authored one-file embedded tests differ only in the effect signature's formal name. Both use a clause that binds `value` and shadows an outer `value`.

- `parameter-shadow` checks termination and ordered application events against pinned native Wasmtime. The result returned into the protected subject is `11`, and the still-visible outer value is `7`. Both events belong to the same embedded test. The native adapter reads the ordered qualified scalar events and uses the selected test's identity to express them in the guest event shape.
- `renamed-parameter-shadow` changes the formal name to `input` without altering the handler clause. The pinned compiler accepts source typing then reports `unknown name value` at codegen. The native snapshot records that diagnostic. A separate KRS query for the identical source requires completion, the two ordered events, and no remaining effect scopes.

This exercises handler scope and parameter binding. Enclosing reads and mutations remain open because both implementations stop before running a handler that captures an enclosing local.

## Replay

Run from `semantics/starstream-krs`. The two oracle environment variables can point to equivalent adapters at the same pinned Starstream revision. The verified local executables were built against `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` using the existing embedded-test and checked-integer observers.

```sh
export STARSTREAM_KRS_DIR="$PWD"
export KRS=/path/to/k-rust/target/debug/krs
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=2
peer="${STARSTREAM_HANDLER_CORPUS:-$PWD/interpret/kink/handler-binders}"

native_target="$PWD/integration/kink/handoffs/native-ledger-oracle/target/debug"
export STARSTREAM_HANDLER_RUNTIME_ORACLE="$native_target/starstream-pinned-token-output-oracle"
export STARSTREAM_HANDLER_CODEGEN_ORACLE="$native_target/starstream-pinned-checked-u64-oracle"

bun "$peer/generate.ts"
"$KRS" kink emit --corpus "$peer"
"$KRS" kink compare --corpus "$peer" --lock "$peer/kink.lock" --jobs 2 --locked --output verdicts
"$KRS" kink query --corpus "$peer" --lock "$peer/kink.lock" --full --locked
```

Use `krs kink accept --corpus "$peer" --projection renamed-handler-codegen` to regenerate the native diagnostic snapshot when deliberately changing the pinned reference.

The locked replay produced one agreeing end comparison, one matching native diagnostic snapshot, and both independent KRS pattern hits.
