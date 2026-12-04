# Compound expression locations

The raw census covers the 40 original single-file Wasm snapshot inputs at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`, including token bodies.
Native observes `Spanned<Expr>` and KRS observes typed parser occurrence ranges.
The census aligns 156 compound expressions.
Their raw starts agree, 118 complete ranges agree, and 38 native ranges include trailing whitespace beyond the KRS syntax range.

The [method-head and standalone-yield comparison](method-yield-core/README.md) observes the direct typed children of those expressions.
The enclosing yield-statement range includes the semicolon and any continuation.
The KRS public method grammar supplies two body brace ranges in `utxo_public.star`.
The [original audit](AUDIT.toml) retains the ranges and form names before method heads and yield expressions were separate KRS occurrences.

The peer comparison covers calls, method calls, runtime calls, raises, emissions, disclosures, groupings, and tuples where the raw range ends at `)` immediately followed by `)`, `,`, or `;`.
It compares the owning body, expression form and original half-open range at each such site.
The native close parser's padding consumes no bytes at these adjacent delimiters.
There are 97 applicable original expressions across 18 fixtures.
The source digests come from the [frozen source inventory](../qualified/SOURCES.toml).

The authored control verifies the two raw observations independently before comparing the adjacent cases.
Its padded call and tuple retain their different end offsets.
It also compares the direct method head and yield expression ranges alongside each observer's enclosing forms.
[Control ranges](CONTROLS.toml)

Use the expression-location observer binaries and pinned parser IR described in the atom corpus setup.

```sh
leaf=syntax/kink/wasm-upstream/expression-locations/compound
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
```
