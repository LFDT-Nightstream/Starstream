# Fresh constructor types in same-family nested patterns

The two inputs match a closed outer prelude enum whose tuple payload contains a second instance of the same enum family.
Each inner tag must be checked against the corresponding inner payload type.
The standalone KRS queries require a completed typed program with the checked `choose` helper.
The frozen native module checker repeatedly reports `E0008` on those exact sources.

In the frozen compiler, `register_prelude_enum` stores constructor types with shared prelude variable IDs.
The TODO in `starstream-compiler/src/typecheck/builtins.rs:217` calls for fresh variables on use.
The positional branch in `starstream-compiler/src/typecheck/infer.rs:1961` retrieves the stored constant type, clones it, and unifies its result and parameters without instantiating the stored type parameters.
This accounts for the same-family discrepancy.
The [prior Option freshness witnesses](../../name-resolution/prelude-source-references/native-defects/standalone/README.md) establish the related failure on different scalar carriers and on a directly nested source enum.

Each required native snapshot is paired with an independent KRS checked-program query on the same source.
The [native receipt](NATIVE-RECEIPT.json) binds the binary, source bytes and raw diagnostic output.
These observations concern static checking and typed publication.

From `semantics/starstream-krs`:

```sh
leaf=typecheck/kink/match-prelude-closed-payload/same-family
export STARSTREAM_MODULE_CHECK_ORACLE=/path/to/frozen/module-check
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
"$KRS" kink query --corpus "$leaf" --locked
```
