# Qualified event and effect lookup

These cases compare the KRS graph checker's admission and entry diagnostic code with the native graph checker at revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. The KRS observer also requires the actual checked event identity, effect/handler key and types, or ordinary helper declaration on the successful cases.

The cases borrow the original `module_exports_all_local_definition_kinds` provider module byte for byte and reuse the named-import alias control. The other entries isolate namespace-qualified emit, raise and handler clauses, ordinary qualified calls, missing effects, and applying `raise` to an ordinary helper. The native observer runs graph checking through `--graph-check`. The shared observation covers admission and diagnostic codes, with checked target assertions made on the KRS side.

From `semantics/starstream-krs`, using the existing native oracle build and a configured KRS executable:

```sh
KRS="$KRS" "$KRS" kink compare --corpus typecheck/kink/name-resolution/qualified-events-effects --locked
```

Set `STARSTREAM_NATIVE_ORACLE` when using a pinned oracle at a different path.

The enum cases borrow the same provider.
Its unit variant is a value and reports E0029 when used with `raise`, `emit`, or `with`.
Its tuple variant is an ordinary callable and reports E0038 under `raise` or `emit`, and E0041 when used as a handler.
A missing variant reports E0001 under all three keywords.
The ordinary enum controls verify that the variant value and constructor still check.

The unit controls use both a named import and the nested name `definitions::Color::Red`.
Each accepted KRS case checks the variant index, its payload, and its enum type.
Bare missing variants report E0001, and missing namespaces report E0017.
A bare tuple constructor in an explicitly enum-typed binding reports E0003.
The native checker also accepts a bare tuple constructor when the binding has no type annotation.
KRS still lacks first-class callable values, so that form is outside the agreement claim.

## Mutation witnesses

- Replacing `FindCallName` with `FindBinding` at `resolve_final_name` removes the event fallback from namespace lookup.
  `qualified-emit` detects this change, and `named-control` exercises the unchanged unqualified path.
- Replacing the qualified branch of `FindEffect` with `MissingNamespace` breaks `qualified-raise` and `qualified-handler`.
  The handler fixture performs its subject raise through a named import, so its qualified lookup is specific to the handler.
