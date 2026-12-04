# Guest tuple payload patterns in Option and Result

The same authored sources run through the frozen Starstream compiler and Wasmtime and through the KRS checked graph and guest.
The emitted events distinguish a successful match, a failed payload test after tag match, and a fallback on a different tag.
The Option witness includes a nested tuple, a public mutable binding, and a marker recorded once before returning the fallback parameter.
Separate Result witnesses exercise the selected tuple type on both Ok and Err.
The direct constructor controls cover inferred Some and annotated Err.
The None control derives its tuple layout from the pattern's integer and Boolean literals.

From `semantics/starstream-krs`, set `STARSTREAM_PRELUDE_TUPLE_PAYLOAD_GUEST_NATIVE` to the frozen disclosure observer directory.
The adapter verifies its provenance.

```sh
"$KRS" kink compare --corpus interpret/kink/prelude-tuple-payload-let-else --jobs 1 --locked
```
