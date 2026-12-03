# Public local disclosure order

The required peer compares acceptance and diagnostic families for public local initialization and assignment.
The two original upstream E0045 source programs retain their bytes.
The controls put an unbound name or disclosure on either side of a failed public-local check, preserve an error inside the RHS, and accept an explicitly disclosed assignment.

Both checkers report an intrinsic RHS failure before disclosure. A well-typed private RHS reports E0045 before an incompatible destination type. A public RHS with an incompatible type reports E0003.
Assignment constraints still specialize contextual integer, tuple, record, `Option` and `Result` values. The UTXO control also checks concrete-to-erased assignment.
The annotated public locals use the same visibility and mutability checks as unannotated bindings.

The generator loads the exact source into the canonical source module graph.
The native peer checks those source bytes.
All 23 required admission and diagnostic comparisons passed locked.
The [warning-order corpus](warnings/FLOW.toml) compares both checker entry points against pinned native. It checks W0001 before and after a failed binding and the storage write from a private parameter.
The public-formal control accepts a private actual for the constructor and public method. Formal visibility governs the parameter binding inside the body.

Set `KRS` and `STARSTREAM_NATIVE_ORACLE` to the configured executables.
Run from `semantics/starstream-krs`.

```sh
leaf=typecheck/kink/upstream/diagnostics/public-disclosure-order
bun "$leaf/generate.ts"
"$KRS" kink emit --package starstream-typecheck --definition graph --corpus "$leaf"
"$KRS" kink compare --package starstream-typecheck --definition graph --corpus "$leaf" --jobs 1 --locked
```
