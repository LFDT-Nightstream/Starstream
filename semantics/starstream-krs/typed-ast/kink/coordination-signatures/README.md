# Coordination script signatures

The native observer uses Starstream `9a13dc8aa368549756f0fbbe559b12cc45ca9f3f`, which includes the `ScriptValueType` API from #356.
It calls `Contract::get_coordination_script` on components compiled from the fixture sources and records the ordered parameters, results, and `has_handles()` decisions.
The checked observer reads the selected coordinator declarations from the checked module graph.
The peer compares ordered fields and cases, built-in Option and Result, user Variant, and whether a value is or contains a UTXO or token handle.

The seven original fixture paths come directly from the checkout.
Each observer verifies the original source bytes against the pinned Git revision.
The `nested_handles` fixture changes the original `option_result` record field to `Option<Utxo>` and the error branch to `Token`.
The `utxo_result` fixture adds a direct nominal UTXO result.
The two identity controls add built-in sums and user enums with the same source layout. These controls inspect component signatures directly.

| Fixture | Compared boundary |
| --- | --- |
| `add` | Two signed 64-bit parameters and one signed 64-bit result |
| `let_else` | Handle-free Option and scalar result |
| `option_result` | Record containing Option and a separate handle-free Result |
| `struct_param` | Ordered record fields and scalar result |
| `utxo_types` | Erased and concrete UTXO source inputs classify as UTXO |
| `if_abi` | UTXO input and signed 32-bit result |
| `token_attach` | Distinct direct token and UTXO kinds across two scripts |
| `nested_handles` | Recursion through a record field's Option and a Result error branch |
| `utxo_result` | Direct UTXO result from a nominal source type |
| `option_identity` | Built-in Option and a same-layout user Variant |
| `result_identity` | Built-in Result and a same-layout user Variant |

The common view retains each sum representation and recursively compares its payloads. It erases concrete resource names where native classification exposes only UTXO or token. The standalone verifier replays source type admission and the observed native lowering panics for all four return controls. [Identity and lowering evidence](IDENTITY-GAP.md)

## Reproduction

Run from `semantics/starstream-krs` with Bun dependencies installed and `KRS` pointing to the configured executable.
The native builder reads the pinned source from Git into a temporary workspace and trims its dependency lock to the observer.
It verifies that each resolved dependency is present in the pinned lock, then builds the observer with Cargo's lock enforced.
Set `CARGO_TARGET_DIR` to reuse an existing native target.
Set `CARGO_NET_OFFLINE=true` when the pinned Cargo dependencies are cached.

```sh
leaf=typed-ast/kink/coordination-signatures
bun "$leaf/build-native.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --lock "$leaf/kink.lock" --locked

bun "$leaf/verify-boundary.ts"
```

Set `STARSTREAM_SCRIPT_VALUE_ORACLE` to use a previously built observer from the same pin.
The builder's `--prepare-only` option verifies the scoped workspace and dependencies without compiling.
The [historical structural receipt](evidence/structural.toml) records the initial nine-case logical projection. The current [KINK lock](kink.lock) records the classification projection.
