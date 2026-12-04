# Qualified expression identifier locations

The locked comparison covers all 40 original single-file Wasm snapshot sources at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
Nine fixtures contain 19 qualified expression paths and 38 identifier components.
The other 31 have no applicable occurrences within the selected owners.
[Source hashes](SOURCES.toml)

The peers compare the syntactic role, the owning top-level callable, UTXO member or embedded test, and each ordered identifier spelling and half-open byte range.
The originals contribute 18 qualified call targets and the `Option::None` read.
The native observer reads every component's `Identifier.span`.
The KRS observer resolves constructor fields from the Definition IR and reads each component's parser provenance.
Imports, type annotations and patterns have their own grammar roles.
Token callbacks have their own owner traversal.
[Atomic expression locations](../completion-target/README.md)

Five whole-expression ranges differ.
The native parser includes a trailing LF in four `option_result.star` expressions and in the hash-preimage constructor call.
Both observers retain their raw whole-expression ranges for inspection, and the component projection compares the identifier ranges directly.
[Recorded expression ranges](ENVELOPES.toml)

Use the native and KRS provenance binaries built from the updated expression-location observers.
The frozen dependency and parser IR settings are those in the atom corpus setup.

```sh
leaf=syntax/kink/wasm-upstream/expression-locations/qualified
"$KRS" kink compare --corpus "$leaf" --jobs 3 --locked
```
