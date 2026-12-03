# Coordination sum representation and native result lowering

The historical [identity evidence](evidence/identity-gap.json) records a checked-artifact gap against native revision `9a13dc8aa368549756f0fbbe559b12cc45ca9f3f`.
The old checked artifact retained ordered cases and payload types for enums, so it represented built-in sums and their same-layout user enums identically.

The checked artifact now retains `Option`, `Result`, and `Variant` representations through type resolution.
Structural compatibility still compares the ordered cases and payloads.
The [coordination signature corpus](FLOW.toml) compares this representation against the pinned runtime's component classification.

| Control | Source types | Native `ScriptValueType` |
| --- | --- | --- |
| `option_identity` | `Option<i64>` and a user enum with `None` and `Some(i64)` | `option<s64>` and a variant whose second case has a one-member tuple payload |
| `result_identity` | `Result<i64, bool>` and a user enum with `Ok(i64)` and `Err(bool)` | `result<s64, bool>` and a variant with one-member tuple payloads |

## Return type admission

The standalone [boundary verifier](verify-boundary.ts) replays both identity discriminators and all four return controls.
It compares the native and checked parameter types for both identities.
For each return control it checks that both checkers accept the source and that the checked result retains the declared tag.

| Control | Parameter representation | Declared result representation |
| --- | --- | --- |
| `builtin_option_to_variant` | `Option` | `Variant` |
| `variant_to_builtin_option` | `Variant` | `Option` |
| `builtin_option_to_builtin_option` | `Option` | `Option` |
| `variant_to_variant` | `Variant` | `Variant` |

The verifier also replays the pinned native component-lowering panics in the historical receipt.
The pinned compiler panics in `starstream-to-wasm/src/component_abi.rs` at line 300 when storing a Variant result and at line 301 when storing an Option result.
Both same-type controls encounter the same failure as the corresponding cross-type controls.

Run `bun typed-ast/kink/coordination-signatures/verify-boundary.ts` from the Starstream KRS workspace using the [pinned observer](README.md#reproduction).
