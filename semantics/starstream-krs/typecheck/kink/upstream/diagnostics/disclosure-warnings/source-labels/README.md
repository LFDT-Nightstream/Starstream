# Primary labels for unnecessary disclosure

The native reference is the source checker at Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Its structured W0001 diagnostic labels the entire `disclose(...)` expression.
The located parser obtains the same expression occurrence from the typed syntax parser, and the checker retains that origin on the warning emitted for the disclosure.
The projection compares phase, diagnostic order, owning module, warning byte range and the exact source slice.
The concurrent errors are compared by code and module, and the formatted warning and error labels retain their own coverage boundaries.

| Control | Warning label |
| --- | --- |
| Original public value | `disclose(counter + 1)` at `[107, 128)` |
| Original nested private disclosure | Outer `disclose(disclose(nextCounter))` at `[123, 154)` |
| Original warning plus error | `disclose(counter)` at `[124, 141)`, followed by E0045 |
| Nested public disclosure | Inner `[133, 150)` then outer `[124, 151)`, followed by E0045 |
| Repeated call arguments | The two identical `disclose(1)` arguments at `[143, 154)` and `[156, 167)` after multibyte layout |
| Failed dependency | W0001 in `defs.star` and W0001 in `entry.star`, followed by the error owned by `defs.star` |

Run from `semantics/starstream-krs` with the configured `KRS`.

```sh
leaf=typecheck/kink/upstream/diagnostics/disclosure-warnings/source-labels
scratch=$(mktemp -d)
bun "$leaf/../verify-inputs.ts"
(cd ../.. && cargo build --locked --manifest-path semantics/starstream-krs/syntax/provenance/Cargo.toml --target-dir "$scratch/build")
"$KRS" emit-k --package starstream-syntax --definition parse --ir --output "$scratch/parse"
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/native.rs" "$scratch/native"
export STARSTREAM_KRS_LOCATED_PARSER="$scratch/build/debug/starstream-located-parser"
export STARSTREAM_KRS_PARSE_IR="$scratch/parse/definition-ir.json"
export STARSTREAM_NATIVE_DISCLOSURE_LABELS="$scratch/native"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
