# Scope lifecycle during a coordinator handler call

This one case uses the exact original seven-module workspace and `effect_main.star::effect_main()` invocation of `starstream-proving-runtime/tests/coordinator_calls.rs::caller_effect_handler_can_invoke_another_script`.
The fixture reader loads the original bytes from pinned Git revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The generator elaborates the entire original workspace once.
The native adapter independently loads those same source bytes and invokes the pinned Wasmtime tracing harness.

The required peer compares the ordered coordinator boundaries plus both positions of the root-owned `Ping` scope.
KRS produces `OpenEffectScope` with its registered effect and later `CloseEffectScope`.
Native emits the scope push and an adjacent registration, then pop.
The first marker follows root entry and precedes the raiser call. The close follows the raiser's reply and precedes the root return.
The handler's nested coordinator invocation takes place between those markers.
The observation concerns lifetime boundaries. The traces leave dynamic visibility to additional raised effects open.

The direct KINK pattern independently checks KRS terminal completion, root registration and close events, and the empty guest scope list.
The separate native snapshot retains the actual statement, global steps and per-instance traces, including the compiled handler frame ID and the synthesized Begin and Finalize steps.
It also preserves the native selected frame check and verifies that the two other histories contain no scope management.
The peer comparison uses logical declarations and trace order. The native snapshot preserves physical script and frame identities.
Circuit satisfaction, argument commitment correctness, proof tamper rejection, and Quint replay remain outside this leaf.

## Replay

Run from `semantics/starstream-krs`.

```sh
export STARSTREAM_KRS_DIR="$PWD"
export KRS=/path/to/k-rust/target/debug/krs
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=2
peer="$PWD/interpret/kink/coordinator-calls/handler-scope"

bun "$peer/build-native.ts"
bun "$peer/generate.ts"
"$KRS" kink emit --corpus "$peer"
"$KRS" kink compare --corpus "$peer" --lock "$peer/kink.lock" --jobs 2 --locked
"$KRS" kink query --corpus "$peer" --lock "$peer/kink.lock" --locked
```

The builder reuses the existing native coordinator observer and appends [the raw observation](native-scope.rs) in a temporary crate using the existing native ledger Cargo lock.
`STARSTREAM_PINNED_REPO` selects a prepared pinned archive and `CARGO_TARGET_DIR` lets Cargo reuse compiled dependencies.
Set `STARSTREAM_COORDINATOR_SCOPE_ORACLE` to select an existing build of the same observer.
Only the portable source, KINK lock, and native snapshot belong in the leaf.

The locked replay held for the required peer. The native snapshot matched, and the independent KRS pattern hit.
