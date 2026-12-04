# Core source ranges for method heads and standalone yields

The two required peers compare the owning body, expression kind and exact half-open byte range in original single-file Wasm snapshot inputs frozen at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The method check covers 18 original method heads across seven fixtures.
The yield check covers ten original standalone yields across six fixtures.
Eight distinct original sources are covered.

The native observer reads the call's field-selection callee and the yield expression directly from the native AST.
The KRS compound observer resolves the parsed postfix callee and the expression-discard value by field name in the emitted Definition IR.
It reads the selected child's typed occurrence range.
The enclosing call, enclosing yield statement and nested receiver observations remain independently available.

The authored method fixture distinguishes a direct receiver, a chained call, a grouped field callee and a field read.
The authored yield fixture distinguishes terminal and continued yields, a yield initializer and an ABI list with a trailing comma.
The required comparisons cover two unpadded authored method heads and three unpadded authored standalone yields.
The two padded cases also assert each observer's exact range and report the difference.
The method head is native `[61, 70)` and KRS `[61, 69)`.
The standalone yield is native `[40, 48)` and KRS `[40, 47)`.
Matching the wider native ranges depends on typed scanner layout.

[Fixture identities and counts](FIXTURES.toml)
[Typed child and parent paths](OCCURRENCES.toml)
[Observer and lock identities](PROVENANCE.toml)

Use the pinned native expression observer described by the [compound comparison](../README.md).
Build the updated `syntax/provenance` observer with the pinned dependencies and emit the `syntax:parse` Definition IR from the same model.
Set `STARSTREAM_NATIVE_EXPRESSION_LOCATIONS`, `STARSTREAM_KRS_LOCATED_PARSER` and `STARSTREAM_KRS_PARSE_IR`.
Use the pinned `sha256lib.wasm` through `STARSTREAM_UPSTREAM_SHA256LIB` for the original hash-preimage source.

```sh
leaf=syntax/kink/wasm-upstream/expression-locations/compound/method-yield-core
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
