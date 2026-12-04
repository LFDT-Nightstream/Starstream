# Adjacent-delimiter block origins

The original inputs contain 20 exact raw block spans whose closing braces immediately precede their delimiters.
The comparison retains each routine identifier and range, block role, ordinal within its routine and role, and exact half-open UTF-8 byte range.
Nineteen match-arm bodies end before a comma, and one binding fallback ends before a semicolon.
The conditional fixture supplies an empty control with other braced constructs.

The native peer extracts the original block ranges from the AST section attested by the frozen snapshot wrapper.
The KRS peer reads the typed KAST child selected by the match-arm body or binding fallback field and its source provenance.
Both sides verify the original source bytes.
The [direct replay receipt](PROVENANCE.toml) binds the exact sources, native snapshots, and typed parser artifacts.
Padded block spans and statement envelopes need [scanner layout occurrences](../../../../docs/krs-typed-source-origins.md#scanner-layout-occurrences).

Use the typed Wasm provenance bindings and parser artifacts described in the [written type comparison](../type-annotation-origins/README.md).
From the Starstream KRS workspace, run the scoped comparison.

```sh
leaf=syntax/kink/wasm-upstream/block-origins
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
