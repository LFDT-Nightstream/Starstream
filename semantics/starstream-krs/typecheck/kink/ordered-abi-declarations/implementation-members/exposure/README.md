# Nominal ABI exposure

The two checkers receive each complete source workspace with its original relative paths.
The native observer uses Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` and projects from the checked module graph.
KRS consumes the canonical syntax graph and resolves ABI names against the checked lexical scope.
The checked comparison preserves each yield operand's declaration identity and source order, each implementation's declaration identity, and the separate declaration and implementation body method orders.
For refused workspaces, it compares ordered diagnostic families and source modules.

| Case | Expected checked observation |
| --- | --- |
| `aliased-implementation-owner`, `transitive-signature`, `transitive-wit-and-path` | Unchanged pending sources now publish the `bridge.star` ABI `Action` for the yield and implementation. |
| `private-alias` | Unchanged pending source reaches the implementation signature and reports E0011. |
| `two-aliases-same-declaration` | Distinct lexical aliases agree on the same declared ABI in the yield and implementation. |
| `ordered-same-spelling` | The yield keeps right then left. Both ABI declarations are named `Shared`, and their module identities differ. Each implementation body retains the reverse of its declaration method order. |
| `imported-empty-marker` | Yield and empty implementation retain the marker identity with no declared or implemented methods. |
| `unknown-last-imported-yield` | The undeclared trailing operand is E0047. |

`known-unimplemented-other-owner.star` implements only the left `Shared` and yields the right `Shared`.
It is a KRS negative witness for declaration membership and a native difference.
Pinned native admits this source in the checker. The native diagnostic observer also admits compilation of the declaration alone.
The companion `known-unimplemented-call.star` adds a call to `Holder::new().third()` through that yield. Native lowering then reports `no callable found for method 6 on type Holder` at the call.
The pinned embedded-test runner reports that no Wasm was available for component construction. The current KRS checker refuses the original yield as `unavailable-yield-abi` before a call can be checked or emitted.
The difference agrees with the native checker TODO to validate that each yielded ABI is implemented.

The `left.star` and `right.star` fixtures are the companions for both known-but-unimplemented sources.
The checked witness reaches the artifact before guest lowering. Registration and runtime method selection have separate guest observations.

From `semantics/starstream-krs` with the configured KRS and `wasm-tools`:

```sh
leaf=typecheck/kink/ordered-abi-declarations/implementation-members/exposure
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/native.rs" "$leaf/.native-oracle"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --locked
```

`STARSTREAM_ABI_YIELD_ORACLE` can select the prebuilt native observer for the same pin.
