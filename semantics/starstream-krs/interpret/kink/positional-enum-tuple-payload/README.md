# Positional enum tuple payload execution

The same authored source runs through the frozen compiler and Wasmtime and through the KRS checked graph and guest.
The source binds a public mutable local in an annotated positional enum pattern containing two levels of tuples.
The event sequence distinguishes successful assignment and each route to the lexical fallback.
The four failing calls vary the nested Boolean, the positional sibling Boolean, the nested u8 literal, and the variant tag respectively.
Each failing call emits one fallback marker and returns the preexisting parameter.

From `semantics/starstream-krs`, set `STARSTREAM_POSITIONAL_ENUM_TUPLE_PAYLOAD_GUEST_NATIVE` to the existing frozen disclosure observer directory.
The adapter verifies that observer's provenance.

```sh
"$KRS" kink compare --corpus interpret/kink/positional-enum-tuple-payload --jobs 1 --locked
```
