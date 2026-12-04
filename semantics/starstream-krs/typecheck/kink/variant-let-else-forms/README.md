# Unit and record variant let-else

These authored controls compare checker admission and diagnostic families with Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The original compiler tests for named positional let-else retain a separate corpus and receipt. [Original cases](../named-variant-let-else/README.md)

An accepted variant let-else lowers to checked `MatchVariants` with a success continuation and a fallback.
Unit patterns preserve the surrounding declaration scope for the success continuation.
Record fields bind only on success, and the fallback is checked in a child scope before those bindings exist.
The empty record and nested positional controls exercise their own binding shapes.

The negative cases check a unit name written as an empty call, a repeated local on success, a missing name in the fallback, an unknown record field, fallback divergence, and the diagnostic difference between bare tuple and record constructors.
These inputs are separate from irrefutable ordinary record or tuple bindings with an else block.

Run from `semantics/starstream-krs` with `KRS` set and `STARSTREAM_MODULE_CHECK_ORACLE` pointing to the frozen native module checker.

```sh
leaf=typecheck/kink/variant-let-else-forms
bun progress.ts run typecheck "$leaf" compare --locked
bun progress.ts run typecheck "$leaf" query --locked
bun progress.ts run typecheck "$leaf" run --locked
```
