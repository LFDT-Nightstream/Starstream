# Attached token transfer with native tracing

The fixture reuses the payment and token contracts plus the same setup and transfer source as the [runtime comparison](../README.md).
Both observers restore the attached token and two holders from setup, then execute the same `transfer_loaded` source.
The [fixture adapter](fixture.ts) verifies all four original source digests before invoking either peer.

| Observation | Receiver placement | Captured result |
| --- | --- | --- |
| Native trace decoding | The coordinator and loaded token share an instance | The detach import carries no trace event blocks. Its callback is classified as ordinary call entry and return. Native decoding rejects same-instance reentry under the atomic import. |
| Native transaction interleaving | The coordinator and loaded token have distinct instances | The token trace contains storage initialization, ordinary detach callback entry and return, attach entry and return, and its storage read. The interleaver reports `MissingStorageRead` for process 3 with three steps remaining. |
| Native and KRS guest prefix | Logical token and holder identities | The same token index 0 records detach from holder 0 with count 0, then attach to holder 1 with count 1. The initial and final stored counts are both 1. |

The two replay failures are native snapshots with their own observed phases.
The independent peer compares callback order, token identity, attachment ownership, and storage using the canonical KRS guest.
The trace projector's event-4 refusal remains a separate observation reported by the parent leaf.
Full transaction replay of the attached transfer remains open.
The finalization leaf compares Quint and KRS using the captured getter and recorded new owner at an isolated post-guest checkpoint. It also checks the stale-owner refusal. [Finalization comparison](finalization/README.md)

At the completion target `583a8b25`, both native snapshots and the independent guest-prefix comparison replayed under the unchanged lock with a fresh cache.
The native replay remains unavailable at the owner-clearing transition after detach.
The receipt identifies the unchanged trace, Quint and public ledger source boundaries. [Completion-target receipt](completion-target.toml)

## Reproduction

Run from `semantics/starstream-krs` with Bun dependencies installed and `KRS` configured.
Set `STARSTREAM_ATTACHED_DETACH_TRACE_ORACLE` to the prepared executable.
The default path is `integration/kink/handoffs/native-ledger-oracle/target/debug/starstream-pinned-attached-detach-replay-probe`.

```sh
leaf=integration/kink/loaded-token-transfer/traced
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```

The native executable uses the Starstream implementation sources at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The preparation step checks the pinned source tree and reconstructs the observer's recorded source and lock from the repository handoff at `363d87bbb58fabb640dc9943ee2c2d7fcc9cd159`.
Its local test host records ownership and registers Wasmtime traces.
The handoff lock reproduces the prior observer dependency context and contains 60 dependency identities outside the release root lock.

To prepare an observer in a fresh checkout with the native dependencies cached:

```sh
pin=87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a
native_archive=$(mktemp -d)
native_observer=$(mktemp -d)
git -C ../.. archive "$pin" | tar -xf - -C "$native_archive"
bun "$leaf/prepare-native.ts" "$native_archive" "$native_observer"
cargo build --offline --locked --manifest-path "$native_observer/Cargo.toml"
export STARSTREAM_ATTACHED_DETACH_TRACE_ORACLE="$native_observer/target/debug/starstream-pinned-attached-detach-replay-probe"
```

To replay at the completion target, use a frozen target archive and the Cargo JSON build log from the [pinned standalone ledger handoff build](../../token-bindings/README.md).
The preparer validates the archive and links the observer with the existing libraries.

```sh
scratch=$(mktemp -d)
bun "$leaf/prepare-native.ts" "$frozen_native_archive" "$scratch" --completion-artifacts "$handoff_artifact_log"
export STARSTREAM_ATTACHED_DETACH_TRACE_ORACLE="$scratch/starstream-pinned-attached-detach-replay-probe"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --cache "$scratch/cache" --locked
```
