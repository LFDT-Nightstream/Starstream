# Original single-file local resource membership

This flow compares concrete UTXO and token membership for all 38 emitted components from the frozen `starstream-to-wasm/snapshots::inputs` originals.
The checked peer uses the original source's checked concrete declarations.
The pinned native peer reads local resource imports and exports from the selected component world.
For each concrete resource, the world alias must reference the resource declared by its `starstream:self` import interface.
The local export must declare an independently owned resource of the same kind.
The comparison retains the two interface names, the actual alias name, and the resource kind.

Twelve components expose UTXOs and three expose tokens.
`token_attach.star` exposes both `holder` and `my-token`, giving 15 resources across 14 components.
The other 24 components have no local resource.
For example, `utxo_nothing.star` has both local UTXO interfaces and an alias even though the resource declares no explicit callable members.
The two rejected original inputs produce no component for this comparison.

The builtin UTXO and token types and dynamic ABI imports are outside this projection.
The [UTXO exports](../original-utxos-completion-target/README.md), [UTXO imports](../original-utxo-imports-completion-target/README.md), and [token interface](../original-tokens-completion-target/README.md) comparisons cover scoped callable members and their logical types.
Synthetic storage and conversion adapters remain in their respective native observations.

From `semantics/starstream-krs`, reuse the [single-file decoder](../../component-exports/original-named-types-completion-target/README.md) and the pinned SHA-256 Wasm library.

```sh
leaf=typed-ast/kink/resource-interface/original-local-membership-completion-target
export STARSTREAM_AGGREGATE_TYPES_NATIVE=/absolute/path/to/pinned/observer-output
export STARSTREAM_COMPLETION_SHA256LIB=/absolute/path/to/frozen/sha256lib.wasm
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 3 --locked
```
