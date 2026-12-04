# Original snapshot token interfaces

This leaf compares three original fixtures from `starstream-to-wasm/tests/snapshots.rs::inputs`.
Both observers verify the fixture bytes against Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.

| Source | Additional token callbacks | Declared storage | Native record carrier |
| --- | --- | --- | --- |
| `token_attach.star` | `my_mint() -> MyToken` | `attached: u64` | `i64` |
| `token_mint.star` | `mint() -> MyToken` | `indexed supply: u32` | `i32` |
| `token_mint_burn.star` | `my_mint() -> MyToken`, `my_burn() -> u64` | `total: u64` | `i64` |

All three declare the two `Token` ABI callbacks `attach(to: Utxo)` and `detach(source: Utxo)` with no results.
The projection includes the owner’s source module and name along with each callback’s source name, kind and ordered explicit signature.
The mint result refers to the nominal token owner.

KRS reads the original source’s checked declarations.
Native assigns callback roles from the independently checked token declaration and reads the actual Wasmtime function types in both `starstream:self/my-token` and `my-token`.
It verifies each callback belongs to the resource declared by its own interface, each mint returns that interface’s owned token, each burn accepts an owned token and attach/detach borrow their token receiver.
The explicit UTXO parameters are borrows of the distinct standard UTXO resource.
Native transport receiver parameters are removed after those checks.
Native reports burn receiver labels `self` and `this`, and the presence of internal `upcast`, `get-storage` and `set-storage` functions separately.

Both checked artifacts preserve declared storage field names, source types and the `indexed` flag.
The native observer also verifies field names and widths against the lowered storage record.
The signed record carriers and the compiler-only transport functions are outside semantic equality.
These comparisons cover component interface facts from the named original sources. They do not execute callbacks, validate storage indexing behavior, or compare full WIT.

From `semantics/starstream-krs`, build the observer from a prepared pinned archive with cached native dependencies.
The comparison requires the binary and its attestation.

```sh
leaf=typed-ast/kink/resource-interface/original-tokens-completion-target
export STARSTREAM_TOKEN_INTERFACE_NATIVE=/absolute/path/to/observer-output
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive "$STARSTREAM_TOKEN_INTERFACE_NATIVE"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```

To inspect native-only metadata from the same observer, pass one of the original sources directly.

```sh
"$STARSTREAM_TOKEN_INTERFACE_NATIVE/observe-token-interface" \
  ../../starstream-to-wasm/tests/inputs/token_mint_burn.star
```
