# Logical coordinator finalization

This adjunct uses the same pinned workspace and four invocations as the coordinator-calls corpus. It compares the finalization owner sequence from the pinned Quint transaction replay with the independently allocated and returned KRS coordinator histories. [Runtime corpus](../README.md)

The native step has no explicit owner operand. The replay consumes the saved native steps and reads the actual before-step `next_coordinator_to_finalize` cursor. Each allocation is matched to its raw history entry by native method identity and arguments. On the KRS side, the existing runtime projection validates the entry, call, return and receive events. The replay reads the entered coordinator IDs, checks that execution closed, and compares those allocation ordinals with the Quint scan.

| Source invocation | Ordered finalization owners |
| --- | --- |
| `main.star::main()` | main, middle, leaf, leaf, middle, leaf, leaf |
| `poke.star::poke(3)` | poke |
| `poke_main.star::poke-main()` | poke-main, poke |
| `effect_main.star::effect-main()` | effect-main, effect-leaf, leaf |

The three altered inputs flip the least significant bit of the first method word for the root entry, the first called entry, and the script in the transaction entry statement. The altered entry and callee fail at their respective `enter_call` actions at indices 1 and 3. The altered statement fails at `begin_execution` at index 0. The script also runs the pinned standalone controls for fresh nested/repeated instances, early finish and duplicate finalization.

The compact native capture retains the pinned source digest, raw transaction steps, entry statement and the original native history boundaries. It came from the source-bound native coordinator observer. The replay supplies empty UTXO, token and signer lists for these coordinator-only fixtures. KRS supplies the actual allocated and returned histories. Quint supplies the transaction-finalization scan. Circuit commitments and native proof acceptance remain separate observations.

From `semantics/starstream-krs`, with Quint installed at the pinned version, use the existing prepared guest capture or regenerate it for the selected KRS definition.

```sh
leaf=interpret/kink/coordinator-calls
# Refresh the guest capture when the selected KRS definitions change.
bun "$leaf/generate.ts"
bun "$leaf/prepare.ts"
bun "$leaf/finalization/replay.ts"
```

The replay stages the pinned Quint source files from Git and writes the rendered tests, logs and ITF state histories into the temporary directory named in its JSON output. Set `QUINT` to select an existing pinned executable.
