# Checked public UTXO methods

This corpus compares the checked facts from two original upstream checker fixtures.
Both checkers publish the concrete UTXO owner, the constructor and public method targets, their parameter types, and the result types of the calls and enclosing scripts.
The native observer resolves each call's `NameId` to the corresponding checked UTXO member.
The KRS observer reads the checked constructor and method declaration IDs and validates their owner against the concrete receiver type.

`utxo_public_method_call` checks `Foo::new().value(42)` with an `i64` argument and result.
`utxo_public_methods_are_contract_specific` checks that `Foo::value` returns `i64` and `Bar::value` returns `bool` through their respective constructors and scripts.
[Original cases](../../FLOW.toml) · [KINK flow](FLOW.toml)

From `semantics/starstream-krs`, build the pinned native observer, prepare the current KRS artifacts, and replay the saved comparison.

```sh
bun typecheck/kink/upstream/checked-facts/build-native.ts
bun typecheck/kink/upstream/checked-facts/public-utxo/prepare.ts
bun progress.ts run typecheck typecheck/kink/upstream/checked-facts/public-utxo compare --locked
```

Preparation records the exact source digest, checker definition digest, and k-rust facade revision.
Regenerate the prepared artifacts after changes to the selected source, checker definition, or checker tooling.
