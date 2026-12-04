# Guest execution of direct enum payload tests

The same two authored sources run through the frozen compiler and Wasmtime and through the KRS checked graph and guest.
The Boolean program exercises both values and the alternate tag for named and positional payloads.
The integer program checks ordered decimal and radix alternatives and their wildcard remainders.
Each integer scrutinee emits a marker so that a repeated evaluation would change the trace.

Set `STARSTREAM_MATCH_ENUM_SCALAR_GUEST_NATIVE` to the frozen disclosure observer directory.
The adapter verifies its provenance.

```sh
"$KRS" kink compare --corpus interpret/kink/match-enum-scalar-payload --jobs 1 --locked
```
