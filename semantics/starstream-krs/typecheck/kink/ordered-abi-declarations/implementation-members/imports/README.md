# Imported ABI implementation signatures

The comparison uses pinned Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` and the canonical KRS checked module graph.
Both checkers receive the same staged workspace bytes and relative paths.
The common provider comes from the existing transitive nominal member corpus.
The WIT control imports the pinned ledger `PublicKey` record and uses the repository's WIT catalog in KRS.

The accepted view projects the resolved implementation parameter and result types, ordered formal names, and the owning checked UTXO and method.
Native ABI type origins come from the defining identifier's module context, and KRS origins come from `DeclId::Declared`.
The refused view compares ordered diagnostic families and source modules.

| Case | Checker observation |
| --- | --- |
| `named-type` and `namespace-type` | Formal and result resolve to `provider.star` declaration `Capability` through each import form. |
| `transitive-signature-unexposed` | The implementation conforms to `Action` imported from a bridge that declares its signature with a private renamed provider type. |
| `transitive-wit-and-path-unexposed` | The bridge's nominal `Capability` and WIT `PublicKey` record survive together into the checked implementation signature. |
| `identical-layout-different-owner` and `identical-layout-different-result` | Byte-identical ABI declarations in distinct modules produce E0031 for an incompatible formal and E0009 for an incompatible result. |
| `private-alias-unexposed` | The bridge's private imported alias fails with E0011. |
| `wrong-qualifier` | The missing namespace fails with E0017. |

## Imported yield boundary

The `pending/` workspaces retain the original constructor exposure clauses.
Pinned native accepts the aliased implementation owner, transitive interface, and mixed WIT/path workspace. It reports E0011 for the hidden alias.
KRS reports `unavailable-yield-abi` first in all four because `PlanYield` reads only locally declared ABI syntax.
The three unexposed controls change only the constructor's `yield(Action)` to `yield()` to reach the separate implementation signature boundary.

For the next checked handoff, resolve implementation headers and each `yield` operand through the existing ABI binding in the visible scope.
Store the resolved `DeclarationId` in `UtxoPart::AbiImplementation.abi` and `List<DeclarationId>` in `Body::Yield.abis`.
The constructor checks the resolved yield identities against the resource's set of implemented identities. Qualifying by module preserves distinct same-spelling declarations, while aliases of one declaration compare equal.
Carry the same identities through `Pending::Yield` and typed publication. The guest's `YieldMethods` then selects implementation parts by identity before projecting exposed method keys.

The pinned dynamic `is` lowering tests method digests in `starstream-to-wasm/src/lib.rs::check_implements_abi`. `TypedAbiMethodDecl::identity` currently returns the method name and tracks type-signature hashing as a TODO.
The checked identity handoff can preserve this dynamic observation policy.
Future signature-aware dispatch or capability changes need their own runtime evidence.
A constructor yielding one alias of an ABI implemented under another alias and a workspace with same-spelling ABI declarations and distinct methods discriminate declaration identity from lexical names.

Run from `semantics/starstream-krs` with the configured KRS, `wasm-tools`, and the pinned observer:

```sh
leaf=typecheck/kink/ordered-abi-declarations/implementation-members/imports
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/native.rs" "$leaf/.native-oracle"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --locked
```

`STARSTREAM_NOMINAL_IMPLEMENTATION_ORACLE` selects a prebuilt observer for the same pin.
