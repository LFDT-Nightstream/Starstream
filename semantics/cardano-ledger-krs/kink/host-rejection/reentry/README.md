# Cardano request rejection and recovery

The corpus reuses the exact [Cardano context source](../../context.star) and the original fixture queue.
The native observer compiles with Starstream `9a13dc8aa368549756f0fbbe559b12cc45ca9f3f` and invokes the exports using the existing Cardano test host.

| Case | Evidence compared against KRS |
| --- | --- |
| Admission refusal | An extra argument to the zero-argument `height_value` is refused before guest entry. The host makes no Cardano request. |
| Entered guest failure | `context` reads block height 17, then its slot request fails because the host reply queue is empty. The active invocation traps, with no remaining effect scopes. |
| Fresh invocation | `height_value` reads block height once and returns the fresh reply 29 as an `i64`. |

KRS additionally checks that the refusal consumes no reply, that both replies in the failed call belong to the same coordinator, and that the attempted follow-up remains pending in the failed sequence.
The positive fresh control starts a new guest configuration.

The native snapshot records two real retries on the original Wasmtime instance.
After the embedding's argument refusal, the retry consumes the queued height and returns 17.
After the entered guest traps, the host supplies a new reply of 29, but the retry returns `cannot enter component instance` without another host request.
The new reply remains queued and both native stacks are empty.
The embedding's argument guard runs before the component call, matching the ordinary host action driver.
Native Store validity has its own snapshot.

Run from `semantics/starstream-krs` with `KRS` configured.
Set `CARGO_TARGET_DIR` to reuse a native dependency target.
Set `STARSTREAM_CARDANO_REENTRY_ORACLE` to use a prebuilt observer from the same pin.

```sh
leaf=../cardano-ledger-krs/kink/host-rejection/reentry
bun "$leaf/build-native.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 1
```

The native builder reuses the [host-failure observer build](../../../../starstream-krs/integration/kink/host-failure/build-native.ts).
It extracts the exact Starstream source pin and checks the scoped Cargo dependency identities against that pin.
The local test host owns the scripted Cardano queue and the per-request observations.
