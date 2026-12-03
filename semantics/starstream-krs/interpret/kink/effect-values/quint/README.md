# Wide effect unit substitutions in pinned Quint

The source is the exact wide-`u64` fixture from `outer_handler_receives_arguments_and_returns_a_wide_scalar` at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. [Original test](../../../../../../starstream-proving-runtime/tests/effect_values.rs)
The native observer records the original 19 execution actions and verifies that they are an exact prefix of the native full transaction trace.
The saved capture retains exact integer literals and the source digest.
The Bun replay checks the original source bytes, then binds all four recorded phase roots against the independent typed KRS effect-value projection.
It renders each captured word as the same centered Goldilocks integer that the pinned Rust Quint bridge uses.

The positive replay reaches `execution_complete`.
The two negative replays each change one field from the original test's selected action and preserve every concrete ITF state before it.

| Replaced field | Rejected action | Predecessor phase | Retained states |
| --- | --- | --- | --- |
| Handler arguments replaced by unit | `enter_effect_handler` | `EffectHandlerPending` | 13 |
| Resumed result replaced by unit | `resume_effect` | `EffectResumePending` | 15 |

Each predecessor has the expected pending `EffectCall` and the exact independently derived argument or result root.
Both unit substitutions leave the rejected transition without a successor.
The Quint checks establish logical argument and result forwarding.
The original transaction SAT and Wasm constraint checks have separate evidence boundaries.

Run from the repository root with the prepared [effect-values KRS checkpoint](../README.md) and pinned Quint dependency available:

```sh
bun semantics/starstream-krs/interpret/kink/effect-values/quint/replay.ts
```

Set `QUINT` to select the pinned Quint executable.
The replay output identifies an evidence directory with the three generated Quint programs, logs and ITF traces.
Set `STARSTREAM_WIDE_EFFECT_NATIVE_ORACLE` to a pinned `--effect-values` observer built with the opt-in `capture_execution` request to additionally re-record and require the entire saved execution to match.
