# Original bitwise source ASTs

The corpus compares normalized source ASTs against the native parser at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The eleven byte-exact inputs come from seven upstream test selectors, including all five sources whose native tests require parsing to succeed and type checking to reject.
The AST comparison preserves the mixed operator grouping, the compact nested generic with a separate right shift, and the shift whose result is discarded. [Native selectors and source hashes](SOURCES.toml) · [Checker comparisons](../../../typecheck/kink/bitwise-upstream/README.md)

Run from `semantics/starstream-krs` with `KRS` configured and `STARSTREAM_NATIVE_AST_ORACLE` selecting the `--parse` observer built from the frozen native revision.
The normalized AST observer is shared with the [Wasm source fixtures](../wasm-upstream/normalized/README.md).

```sh
leaf=syntax/kink/bitwise-upstream
bun "$leaf/generate.ts" --check
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 2
```
