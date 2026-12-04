# Cross-contract coordination import

This leaf covers the original `cross_contract` workspace from `starstream-to-wasm/tests/snapshots.rs::multifile`. Both observers verify the bytes of `main.star` and `other.star` against Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`. Each case selects a distinct entry from that same workspace.

| Selected entry | Provider | Interface | Function | Parameters | Results |
| --- | --- | --- | --- | --- | --- |
| `main.star` | `other.star` | `starstream:contract/scripts` | `helper` | none | `i64` |
| `other.star` | no coordination imports | | | | |

The KRS observer reads the selected checked module’s coordinator bindings and resolved path edges. It matches each binding to the provider’s declared script, verifies the ordered signature against the provider declaration and uses the existing typed component-spelling rules.
The projection assigns the coordination interface name to these cross-contract script bindings.

The native observer compiles the original contracts in dependency order and reads the selected Wasmtime component type. It matches the function’s external ID to the digest of an actual compiled workspace component and verifies the provider exports a function with the same ordered signature. The native observer also prints the raw external ID. The KINK projection compares logical provider paths and signatures. The binary digest, complete WIT and KRS Wasm emission are outside the projection.
The required KINK check compares the two observers directly. The transport definition only carries the case inputs.

From `semantics/starstream-krs`, build the narrow observer using a prepared pinned source archive with cached native dependencies. The builder verifies archive source blobs and lock package identities before linking. The comparison requires the binary and its attestation.

```sh
leaf=interpret/kink/graph/cross-contract/component-import
export STARSTREAM_COORDINATION_IMPORT_NATIVE=/absolute/path/to/observer-output
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive "$STARSTREAM_COORDINATION_IMPORT_NATIVE"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
