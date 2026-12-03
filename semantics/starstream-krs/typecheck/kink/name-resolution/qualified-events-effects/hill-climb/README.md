# Qualified event and effect graph mutations

This leaf uses the three successful namespace cases from the parent corpus.
The generator passes those exact bytes and the original pinned provider to the syntax graph loader.
The independent native comparison checks that each input graph matches its source-derived fixture, then invokes the pinned native graph oracle on that same workspace.

The mutation campaign observes checker outcome, diagnostic reason and checked artifact.
The event mutation bypasses fallback lookup for a qualified name.
The effect mutation rejects every qualified effect.
The handler fixture raises its subject through a named import, so the qualified effect lookup in that fixture occurs at the handler.

Run the following from `semantics/starstream-krs` with a configured `KRS` executable and the native oracle for revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.

```sh
leaf=typecheck/kink/name-resolution/qualified-events-effects/hill-climb
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink run --corpus "$leaf" --jobs 2 --compile-workers 1 --locked
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```

Set `STARSTREAM_NATIVE_ORACLE` when using the pinned oracle from a different path.
Use `krs kink run --full` to inspect each mutant against all three cases.
