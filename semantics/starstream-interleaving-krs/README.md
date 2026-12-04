# Starstream interleaving checkpoints

## Transaction commitment

The `transaction-commitment` definition consumes the verifier's statement and packed root map.
It checks owner allocation ranges, token references, and field words before encoding ordered records as eight-word blocks with zero padding.
KINK can inspect the emitted blocks directly and compares their fold with the pinned native verifier output. [Direct corpus](kink/transaction-commitment/FLOW.toml) · [Live comparison](../starstream-krs/integration/kink/transaction-commitment/README.md)

The 13 direct cases cover all 177 Tier-one obligations, distinguish all 19 automatic flips, and kill all nine authored mutations.
Five typed refusal comparisons agree with the pinned native verifier. [Inputs, replay, and lock](kink/transaction-commitment/README.md)

## UTXO output scan

The `utxo-scan` definition starts with allocation-ordered lifecycle and storage checkpoints after guest execution.
It checks trailing UTXO getters, records storage and ordered ABI reads for live slots, skips consumed slots, and advances the output cursor to the token region.
The input retains logical storage values and ABI names.
[Exact original fixture, native comparisons, and replay commands](kink/utxo-finalization/README.md)

## Token attachment

The `token-attach` definition models scheduling and callback entry at a process replay checkpoint.
It resolves both handles in the current coordinator, binds ownership, and verifies the callback interface and destination alias against pinned Quint. [Cases and replay](kink/token-attachment/README.md)

## Token storage getter

The `token-getter` definition models the interleaving verifier's `get_token_storage` step.
It starts at an already established replay checkpoint and reads the token output declarations from the transaction statement.
The verifier owns the output cursor, ABI read count, token interface table, and live ownership relation.
Loading and attaching tokens occur earlier in replay and produce the checkpoint that this step consumes. [Native replay model](../../starstream-interleaving-spec/spec/starstream.qnt)

The getter requires a running transaction with an empty call stack and no pending ABI reads.
It subtracts the UTXO allocation count from the output cursor to select a token output.
The selected token must exist and its declared output must agree with the presented interface, storage, and live owner.
`Advanced` records the successor cursor. `Disabled` records that the action has no successor.
All other verifier state is preserved by an enabled getter.
The package covers this replay step. Guest execution, ledger persistence, and circuit proofs use their own models.

### Native comparison

The five cases use the pinned `test_token_getter_*` Quint selectors at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
They begin after the UTXO storage and ABI scan.
Each negative changes one part of this checkpoint or getter input. The cases cover a missing live owner, a wrong declared owner, a wrong presented interface, and mismatched storage.
The native observer checks the shared checkpoint prefix, the positive cursor change, and the absence of a successor for each disabled getter through the ITF traces.
The getter arguments come from Quint's parsed test definitions. [Quint selectors](../../starstream-interleaving-spec/spec/test.qnt#L75) · [Corpus](kink/token-finalization/FLOW.toml)

The input projection retains exact integers and maps token IDs and owner UTXO IDs to separate positions in the typed checkpoint.
The native peer runs the original selectors and answers only their observed checkpoint and getter inputs.
The KRS rule computes the result from the supplied state relations.
The missing-owner case kills the mutation that accepts the statement owner as a fallback for an absent live owner. [Mutation](kink/token-finalization/MUTATIONS.toml) · [Lock](kink/token-finalization/kink.lock)

Run from `semantics/starstream-interleaving-krs/` with the configured KRS executable and the pinned Quint package installed under `starstream-interleaving-spec/node_modules/`.

```sh
"$KRS" check --package starstream-interleaving-krs --definition token-getter
"$KRS" kink emit --corpus kink/token-finalization
"$KRS" kink compare --corpus kink/token-finalization --locked
"$KRS" kink query --corpus kink/token-finalization --locked --no-explain
"$KRS" kink coverage --corpus kink/token-finalization --locked
"$KRS" kink run --corpus kink/token-finalization --locked
```

`bun kink/token-finalization/observe-native.ts --capture` regenerates the five input documents from the native checkpoints and selector arguments.

The additional [guard controls](kink/token-finalization/guard-controls.qnt) extend the same pinned checkpoint. They exercise the Loading and Finished phases, cursor bounds, an unallocated token, a mismatched output index, and short storage. The short-storage control keeps the supplied and declared storage equal so it isolates the length check. The native peer checks that each getter has no successor.

`bun kink/token-finalization/observe-native.ts --capture --guards` regenerates the guard input terms. The original selectors and authored guard controls have separate KINK comparison views.

All twelve comparisons and pattern claims pass. KINK covers every rule and condition requirement and distinguishes all eight automatic condition flips. Its two open syntax targets name `Phase::Loading` and `Phase::Finished`. The readiness rule checks `Running` and the same fallback handles both other phases. Separate native comparisons and KINK claims verify each input phase. [Coverage and query lock](kink/token-finalization/kink.lock)
