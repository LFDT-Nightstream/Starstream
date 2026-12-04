# Named aggregate and resource declaration origins

The required KINK peer compares all 40 original `starstream-to-wasm/snapshots::inputs` source files at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
Twenty-two files contain a struct, enum, UTXO or token declaration, and the remaining 18 agree on an empty projection.

The observers compare 4 structs, 5 enums, 17 UTXOs and 3 tokens in source order.
They retain the spelling and half-open UTF-8 byte range of each declaration name, each of the 11 variant labels and each of the 19 named field declarations.
Each field belongs to its original written struct, enum variant, UTXO or token.
The written type annotation peer also records field identifier ranges for annotation ownership. This projection compares the complete declaration and member lists, including the resource declarations that fail typechecking and empty named declarations.

The native observer reads the pinned raw AST sections already verified by the native wrapper with `INSTA_UPDATE=no`.
The KRS observer follows the definition's typed declaration fields and reads the same written identifiers through Wasm parser provenance.
Both validate the input bytes, including the linked hash-preimage fixture.
Whole declaration and token layout ranges, formatting, and backend artifacts have separate comparisons. [Native wrapper receipt](../../../../docs/native-baseline.toml)

The replay uses `STARSTREAM_KRS_PROVENANCE_BINDINGS`, `STARSTREAM_KRS_PROVENANCE_WASM`, `STARSTREAM_KRS_PARSE_IR` and `STARSTREAM_KRS_PARSE_DEFINITION`.
Use matching `starstream-syntax:parse` IR and K artifacts.
Run the comparison from `semantics/starstream-krs`.

```sh
leaf=syntax/kink/wasm-upstream/named-declaration-origins
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 2 --locked
```
