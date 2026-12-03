# Coordinator call traces

The corpus reconstructs the seven-module workspace at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` and runs four original invocations. [Native tests](../../../../../starstream-proving-runtime/tests/coordinator_calls.rs)

| KINK case | Runtime assertions exercised |
| --- | --- |
| `repeated-nested-calls` | Seven separate coordinator histories, six ordered imported calls and replies, and root replies `23` then `8589934595`. |
| `same-script-identity` | `poke(3)` opens the same trace as an entry or imported callee. The imported caller has a distinct script identity. |
| `handler-calls-script` | The handler on the root coordinator calls a fresh leaf coordinator while the first callee is waiting for its effect reply. Three histories distinguish the caller, raiser, and leaf. |

The native observer resolves actual trace identities against the digests and export names of the compiled components.
For the paired `poke` runs it checks identity bytes, arguments, and exact native per-instance trace equality.
The KRS observer resolves the checked declaration and verifies that each enter and receive event matches its call's process, arguments, and result.
The peer view compares the ordered call, entry, return, receive, and effect boundaries, as well as their grouping into coordinator instances.
The native observer checks the host-synthesized transaction entry and finalization separately.

The original by-value test covers construction of native component templates.
The runtime comparison leaves that artifact property, Wasm constraints, circuit acceptance and commitment tamper rejection open. The standalone replay compares logical finalization order from saved captures and exercises the altered entry identities in Quint. [Logical finalization replay](finalization/README.md)

Generate the inputs and prepare the KRS observations from `semantics/starstream-krs`.
Preparation records the emitted K definition digests and the pinned workspace source digest.
Regenerate the observations after relevant changes before attributing a lock replay to the new definitions.

```sh
cargo build --offline --locked --jobs 2 --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
bun interpret/kink/coordinator-calls/generate.ts
KRS_STAGE_CACHE_DIR="$TMPDIR/starstream-krs-compiled-stages" bun interpret/kink/coordinator-calls/prepare.ts
"$KRS" kink emit --corpus interpret/kink/coordinator-calls
bun progress.ts run interpret interpret/kink/coordinator-calls compare --locked --jobs 2
```

Set `STARSTREAM_KRS_WORKSPACE` to prepare against a frozen KRS source tree.
Set `STARSTREAM_NATIVE_LEDGER_ORACLE` to use a separately built observer with the exact pinned native Starstream source.
