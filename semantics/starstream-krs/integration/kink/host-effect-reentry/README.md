# Same-instance ABI effect re-entry

This corpus uses the exact `EFFECT_REENTRY` literal and `main()` invocation of
`starstream-proving-runtime/tests/runtime_e2e.rs::effect_handler_reentry_satisfies_the_circuit`
at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The source SHA-256 is `9727f7fb1c49c8f69e57a3c4e7de411a0c7bcf72a45172187aece55ef3978197`.
The generator extracts the original whitespace and elaborates it as a checked graph.

The native runtime receives the ABI raise as a host import.
Its effect dispatcher calls the selected handler export on the existing component instance while the raiser is suspended.
The native adapter invokes the pinned tracing harness and checks both original non-proof assertions, the exact single-instance history and the interleaved execution with its host-generated entry step.
The native checks retain the exact compiled frame ID, effect hash, handled status, and unit arguments and results.

The peer compares the single logical instance, scope registration for `foo#hello`, raise, handler entry and return, resume of the same raiser, scope close, and root return.
It retains unit payloads and their boundary order.
The native scope push and subsequent registration are one logical open event.
The guest observer checks every event's owner, and the direct KINK query checks an empty scope list after successful completion.
The test permits the source interpreter's existing effect rules to implement this callback without a physical component frame ID.

The second case uses the exact `UNHANDLED_EFFECT` input from `effect_raised_after_its_scope_is_popped_is_unhandled` at the same pin.
Both peers trap with an unhandled effect. The KRS query observes scope closure, then the later raise and trap on the same coordinator, with empty remaining scopes.

The ordinary effect suite already compares scalar application events and unhandled-effect termination.
Scalar effect-value peers compare arguments and resumed values across a UTXO-to-coordinator handler boundary.
The scope-walk and caller-handler comparisons observe search, selected ownership, or calls from a handler.
The host failure and spinner cases exercise fresh invocation or diagnostic recovery.
This corpus adds positive semantic re-entry through the same ABI effect and original instance trace, including exactly where handler return and raiser resumption occur.

The original circuit assertions and Wasm constraints are separate obligations.
Arbitrary callbacks into a guest suspended on a WIT request and resource state after rejected callbacks remain open.
The existing host action queue supplies a result or failure to a waiting request.
A WIT callback boundary would additionally need to identify the pending request, the authorized callback target, and the suspended caller to resume after that callback.
The ABI effect handler's lexical scope search supplies these relationships for the effect path.

## Replay

Run from `semantics/starstream-krs` with the configured KRS executable.
For the scratch copy, set `STARSTREAM_SAME_INSTANCE_EFFECT_CORPUS` to its directory.
The native builder can reuse a pinned archive supplied through `STARSTREAM_PINNED_REPO` and the existing ledger-oracle target.
Set `STARSTREAM_SAME_INSTANCE_EFFECT_ORACLE` to reuse a prebuilt observer.

```sh
export STARSTREAM_KRS_DIR="$PWD"
export KRS=/path/to/k-rust/target/debug/krs
export CARGO_NET_OFFLINE=true CARGO_BUILD_JOBS=2
leaf="${STARSTREAM_SAME_INSTANCE_EFFECT_CORPUS:-$PWD/integration/kink/host-effect-reentry}"

bun "$leaf/build-native.ts"
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --lock "$leaf/kink.lock" --locked
"$KRS" kink query --corpus "$leaf" --lock "$leaf/kink.lock" --locked
```
