# Wide effect unit substitutions in Quint

The source is the exact wide-`u64` fixture from `outer_handler_receives_arguments_and_returns_a_wide_scalar` in the checkout. [Original test](../../../../../../starstream-proving-runtime/tests/effect_values.rs)
The native observer records the original 19 execution actions and verifies that they are an exact prefix of the native full transaction trace.
The saved capture retains exact integer literals and the source digest.
The Bun replay checks the original source bytes, then binds all four recorded phase roots against the independent typed KRS effect-value projection.
It renders each captured word as the same centered Goldilocks integer that the Rust Quint bridge uses.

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

Run from the repository root with the prepared [effect-values KRS checkpoint](../README.md), the built [native ledger oracle](../../../../integration/kink/handoffs/native-ledger-oracle/Cargo.toml) and the checkout's Quint dependency installed:

```sh
bun semantics/starstream-krs/interpret/kink/effect-values/quint/replay.ts
```

The replay stages the checkout's Quint specification. Set `QUINT` to select a Quint executable of the version it pins.
The replay runs the prebuilt oracle without building it, so rebuild the oracle from the checkout first.
The replay output identifies an evidence directory with the three generated Quint programs, logs and ITF traces.
The replay re-records the execution with the oracle's opt-in `capture_execution` request and requires the entire saved execution to match. Set `STARSTREAM_WIDE_EFFECT_NATIVE_ORACLE` to select a separately built observer of the same checkout.
