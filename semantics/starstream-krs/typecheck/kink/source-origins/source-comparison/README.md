# Diagnostic labels from source

The original `helper_type_error_names_helper` sources are verified byte-for-byte against Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` on both paths.
The pinned native compiler reports the primary diagnostic label through its structured API.
On the KRS path, a native adapter calls the pinned k-rust parser's typed provenance API, annotates the negation operand, and runs the existing syntax normalization rules.
The ordinary Bun workspace loader and graph checker use the resulting AST.
The peer check compares the diagnostic family, owning module, byte range, and source slice. [Original native assertion](../../../../../../starstream-to-wasm/tests/multifile.rs#L115) · [Comparison](kink.lock)

The original label is `[28, 29)` in `helpers/negate.star` and slices `1`.
The repeated-literal case checks the second occurrence after multibyte layout.
The variable control without trailing layout agrees at `[28, 33)`, and the signed control is accepted by both.

The separate `unsigned-variable-operand` check records an open discrepancy on the exact same source.
In `fn neg(value: u8) -> i64 { -value }`, native selects `[28, 34)` and includes the trailing space. KRS selects `[28, 33)`.
Removing just that space makes both ranges equal. The report-only check keeps the raw difference visible. [Case declarations](FLOW.toml)

Both peers also compare the original `cross_file_argument_label` workspace against the pin.
The primary label is `5` at bytes `[103, 104)` in `main.star`. The related label is `bool` at bytes `[145, 149)` in `helpers/flags.star`.
The KRS checker publishes the argument's range and resolved target. The observer uses the one-based argument position to read the formal type range from the target module's parsed declarations.
A same-file control with `value(5, 5)` verifies that the mismatch points to the second `5` and its parameter type. [Original snapshot](../../../../../../starstream-to-wasm/tests/snapshots/multifile@cross_file_argument_label.snap) · [Comparison](kink.lock)

The original `utxo_storage_err.star` reports E0001 at bytes `[96, 103)` in its script body.
The parser adapter uses the Definition IR to recognize bare identifiers in `Body` positions, including nested block tails, and retains the parser's occurrence ranges.
The checker attributes an unbound read using the range on the identifier it looked up.
A control reads the same spelling successfully in an earlier function and checks the later failing occurrence after multibyte layout. [Original source](../../../../../../starstream-to-wasm/tests/inputs/utxo_storage_err.star) · [Comparison](kink.lock)

Run from `semantics/starstream-krs` with the pinned `KRS` executable configured.

```sh
leaf=typecheck/kink/source-origins/source-comparison
scratch=$(mktemp -d)
(cd ../.. && cargo build --locked --manifest-path semantics/starstream-krs/syntax/provenance/Cargo.toml --target-dir "$scratch/build")
"$KRS" emit-k --package starstream-syntax --definition parse --ir --output "$scratch/parse"
bun typecheck/kink/upstream/checked-facts/build-native.ts "$leaf/native.rs" "$scratch/native"
export STARSTREAM_KRS_LOCATED_PARSER="$scratch/build/debug/starstream-located-parser"
export STARSTREAM_KRS_PARSE_IR="$scratch/parse/definition-ir.json"
export STARSTREAM_NATIVE_ORIGIN_ORACLE="$scratch/native"
bun progress.ts run typecheck "$leaf" compare --jobs 2 --locked
```
