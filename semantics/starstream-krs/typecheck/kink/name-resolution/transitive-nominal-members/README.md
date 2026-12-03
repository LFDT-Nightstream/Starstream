# Transitive nominal members

A helper imported from a bridge can return a resource declared by a third module.
The caller can dispatch on the returned resource because its type retains the producer's declaration identity.
The bridge still exports only its own lexical declarations.

`fixtures/named` holds the original three-file reproducer.
Changed files in each sibling directory take the place of files from `named`.
The static checker cases cover named and namespace imports at both hops, a fourth relay module, nominal ABI values, and two resources named `Counter`.
The negative cases check hidden bare and qualified constructors (E0017) and private and other-owner methods (E0048).
The KRS source graph uses the fixture-relative module IDs and preserves the exact source bytes and relative dependency paths.

The static comparison projects admission and diagnostic family from the KRS checker graph and pinned native compiler.
The two linker mutations remove declaration-indexed metadata at publication or at a named import.
A focused mutation run on the original named fixture detects both omissions.
The full corpus lock records the unit-wrapper fixture as the first witness for each mutation.

The runtime child consumes the checked graph of `direct-runtime`.
That fixture adds a unit test around the original script and shares the original bridge and producer.
The native component and KRS guest both emit `observations/value(42)`.
The separate KRS query also observes creation and the method call on the producer's resource, and the surviving live resource retains that declaration identity.
The native adapter's selector for an ordinary export supplies an empty result buffer, so the unit wrapper provides the scalar observation on both paths.

The native reference is pinned to Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
`STARSTREAM_NATIVE_ORACLE` selects its graph-check observer.
`STARSTREAM_TRANSITIVE_RUNTIME_ORACLE` selects its existing embedded-test observer.

Run from `semantics/starstream-krs` with `KRS` set to the configured executable.

```sh
leaf=typecheck/kink/name-resolution/transitive-nominal-members
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink emit --corpus "$leaf/runtime"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
"$KRS" kink run --corpus "$leaf" --jobs 1 --locked
"$KRS" kink compare --corpus "$leaf/runtime" --jobs 1 --locked
"$KRS" kink query --corpus "$leaf/runtime" --locked
```
