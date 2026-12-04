# Original token callback source locations

The three original token fixtures at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a` compare 11 expression atoms in ten token callable bodies.
The owner includes the declared token, member ordinal and callable name.
ABI callbacks also preserve the implemented ABI and its method ordinal.
Empty callbacks carry the same owner data and an empty atom list.
The projection observes exact byte ranges of bare reads, integers and Booleans in mint, burn and implemented methods.

Use the pinned native observer and parser provenance bridge from the [atomic expression locations setup](../completion-target/README.md).

```sh
leaf=syntax/kink/wasm-upstream/expression-locations/token-bodies
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
