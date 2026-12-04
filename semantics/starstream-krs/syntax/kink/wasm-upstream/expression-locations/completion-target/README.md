# Atomic expression locations at the completion target

This corpus compares atomic expression locations in top-level functions, coordination scripts, UTXO members, and embedded test bodies from all 40 original `starstream-to-wasm/snapshots::inputs` fixtures at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
It checks owner order within each group and exact byte ranges for bare identifier reads, integers and Booleans.
A callable with zero selected occurrences contributes no locations.
Qualified paths, compound expression envelopes, and token callback locations have separate applicability.
The previous location comparisons retain their original pin and lock.

Run from `semantics/starstream-krs` with the pinned KRS CLI and `STARSTREAM_KRS_LOCATED_PARSER` pointing to the built parser provenance bridge.
Set `STARSTREAM_UPSTREAM_SHA256LIB` to the Wasm library built in the [completion-target native snapshot run](../../../../../docs/native-baseline.toml).
The original hash-preimage case imports that library, and its bytes are checked before the native AST read.

```sh
leaf=syntax/kink/wasm-upstream/expression-locations/completion-target
scratch=$(mktemp -d)
bun typecheck/kink/upstream/checked-facts/build-native.ts \
  --revision 583a8b2511f3ada84e9d10e2977b357e8bbc468a "$leaf/../native.rs" "$scratch/native"
"$KRS" emit-k --package starstream-syntax --definition parse --ir --output "$scratch/parse"
export STARSTREAM_NATIVE_EXPRESSION_LOCATIONS="$scratch/native"
export STARSTREAM_KRS_PARSE_IR="$scratch/parse/definition-ir.json"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
```
