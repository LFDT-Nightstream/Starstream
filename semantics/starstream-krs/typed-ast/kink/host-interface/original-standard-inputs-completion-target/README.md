# Standard interfaces in original single-file components

This corpus covers all 38 emitted components in the frozen `starstream-to-wasm/snapshots::inputs` originals.
All import `starstream:std/builtin`.
Twelve import `starstream:std/utxo-context` and 26 do not.

The **conformance** check parses the pinned `builtin.wit` and `utxo-context.wit` as typed Resolve data.
The selected component in the original snapshot specifies which interfaces apply to that reference row.
The actual native component supplies its own decoded selected-world imports.
A shared projection compares complete resource and function membership, nominal owners, borrowed or owned argument positions, implicit method receivers, ordered labels, compound scalar carriers, and results.

The separate **applicability** check derives the context requirement from local UTXO declarations in the checked source module and compares it with actual native interface membership.
Every emitted component in these originals receives the builtin.
`utxo_nothing.star` needs the context despite having no method or user storage declaration.
The token-only `token_mint.star` has no context import.
The [workspace cohort](../original-standard-workspaces-completion-target/README.md) applies the same checks to entry-owned linked declarations.

ABI conformance to the source WIT and applicability from checked declarations are the two assertions.
Guest behavior, KRS component emission, alias numbering, and physical Wasm encoding are separate observations.

From `semantics/starstream-krs`, reuse the [pinned single-file decoder](../../component-exports/original-named-types-completion-target/README.md), the pinned SHA-256 Wasm library, and `wasm-tools` for WIT parsing.

```sh
leaf=typed-ast/kink/host-interface/original-standard-inputs-completion-target
export STARSTREAM_AGGREGATE_TYPES_NATIVE=/absolute/path/to/pinned/native-decoder
export STARSTREAM_COMPLETION_SHA256LIB=/absolute/path/to/frozen/sha256lib.wasm
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 1 --locked
```
