# Atomic expression locations in original Wasm fixtures

The eight sources are unchanged inputs to `starstream-to-wasm/tests/snapshots.rs::inputs` at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
The native observer walks the entry program returned by `ModuleGraph::from_entry`, the same AST printed by the original wrapper.
The KRS bridge requests parse provenance and classifies tokens through their enclosing Definition IR fields of sort `SourceExpr` or `Body`. Callable name and body slots also come from the Definition IR.

The peers compare the callable and the ordered expression occurrences selected inside its body. The projection covers eleven bare-read identifier ranges, eighteen integer literal ranges across all four radices, and five Boolean literal ranges.
KRS records each raw occurrence path, and the observer checks that the paths are distinct within a callable.
In `while_simple.star`, the two `foo` reads occupy `[51, 54)` and `[77, 80)`. The binder and assignment target have separate grammar roles.

The second group observes the discarded literals in `if_elseif_else.star`, reads and literals around the bare returns in `multiple_functions.star`, and the two `item` receivers in `struct_param.star`.
The syntax parser accepts `utxo_storage_err.star` and both peers locate its read of `counter` at `[96, 103)`. The checker rejects the read separately with E0001. [Checker diagnostic](../../../../typecheck/kink/source-origins/source-comparison/README.md)

A byte-verified applicability probe of the 36 inputs outside the initial four found thirteen with no top-level callable and three with only empty callables (`empty.star`, `import_public_key.star`, and `utxo_types.star`).
The native observer reports those empty callable owners and the KRS body collector omits them. They yield no selected expression locations.
The initial native traversal stopped on nineteen of the 36 inputs. The added statement, return, and receiver traversal admits three of those sources in this batch. The other sixteen remain outside this comparison.
Call arguments, qualified reads, match arms, effect scopes, resource bodies, and embedded tests need their own traversal and occurrence alignment.

The native bare-name expression wrapper includes trailing padding in these fixtures. The bare-read projection uses the exact native `Identifier.span`, while the native observer also emits the original expression range for inspection.
Integer literal expressions are unpadded.
The original Boolean ranges agree where the grammar consumes no padding after the token. A separate probe of `if (false )` retains the native padded span discrepancy.
Qualified name and compound expression locations remain open here, along with the general padded expression envelope. [Source origin requirements](../../../../docs/krs-typed-source-origins.md)

Run from `semantics/starstream-krs` with the configured pinned `KRS` executable.

```sh
leaf=syntax/kink/wasm-upstream/expression-locations
scratch=$(mktemp -d)
cargo build --locked --manifest-path syntax/provenance/Cargo.toml --target-dir "$scratch/build"
"$KRS" emit-k --package starstream-syntax --definition parse --ir --output "$scratch/parse"
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/native.rs" "$scratch/native"
export STARSTREAM_KRS_LOCATED_PARSER="$scratch/build/debug/starstream-located-parser"
export STARSTREAM_KRS_PARSE_IR="$scratch/parse/definition-ir.json"
export STARSTREAM_NATIVE_EXPRESSION_LOCATIONS="$scratch/native"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --package starstream-syntax --definition snapshot-input --corpus "$leaf" --jobs 2 --locked
```

The KRS bridge's opt-in view returns raw occurrence paths and byte ranges from the parser.

```sh
"$STARSTREAM_KRS_LOCATED_PARSER" "$STARSTREAM_KRS_PARSE_IR" while_simple.star --expression-leaves \
  < ../../starstream-to-wasm/tests/inputs/while_simple.star
```
