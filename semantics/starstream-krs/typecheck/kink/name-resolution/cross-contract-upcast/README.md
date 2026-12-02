# Cross-contract UTXO upcast

The corpus loads the original `main.star` and `provider.star` as a workspace with two contract entries.
The ordinary source loader and checker resolve `Provider::Holder` to the UTXO declaration `provider.star::Holder`.
The checked `coerce_holder` helper passes that declaration's resource argument through an explicit `ResourceUpcast` to `AnyUtxo` in its call to the local `consume` helper. [Original sources](../../../diagnostics-kink/cases/codegen/cross-contract-upcast/) · [Checked graph query](EXPECTATIONS.toml)

The native checker accepts the same workspace.
Native Wasm generation reports `no upcast function found for type Holder` at the argument in `main.star`.
The required native snapshot retains the code generation phase and rendered diagnostic.
`coerce_holder` is private in the original source, and this case observes its upcast in the checked artifact. [Native snapshot](snapshots/native-cross-contract-upcast-codegen/workspace.toml.json) · [Flow](FLOW.toml)

Run from `semantics/starstream-krs/` with the configured `KRS` and native oracle.

```sh
bun typecheck/kink/name-resolution/cross-contract-upcast/generate.ts
"$KRS" kink emit --corpus typecheck/kink/name-resolution/cross-contract-upcast
bun progress.ts run typecheck typecheck/kink/name-resolution/cross-contract-upcast compare --locked
bun progress.ts run typecheck typecheck/kink/name-resolution/cross-contract-upcast query --verify --locked
```
