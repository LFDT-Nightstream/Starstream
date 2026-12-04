# Bare nested qualified values

The original native tests `typecheck::tests::unknown_enum_error` and `typecheck::tests::unknown_enum_variant_error` provide the exact bare-value controls at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The first reports E0017 for the missing namespace `Missing`.
The second reports E0001 for the missing final member `Pong` of the known enum `Message`.

The two authored controls insert an intermediate path segment into those shapes.
The pinned checker reports E0017 for the missing outer namespace in `Missing::Inner::Value` and for the missing child namespace in `Message::Inner::Ping`.
The two original native module tests with three-component paths use calls, so they exercise call planning.
The existing `qualified-unit-value` graph case reaches a real unit enum variant through an imported module.
The coverage check here runs the standalone checker, where a bare path with three components reaches `crate::plan::plan_nested_qualified_value`.
The native comparison observes admission and diagnostic family, and the mutation check observes rejection reason.
Both nested controls fire the equation in the Tier-one report.
The missing outer namespace control kills the mutant that changes the rejection reason from `unknown-namespace` to `unbound-name`.

Use the completion-target module checker from the original bitwise and literal-let-else comparisons, or build it with the pinned recipe below.

```sh
leaf=typecheck/kink/upstream/diagnostics/nested-qualified-values
export STARSTREAM_MODULE_CHECK_ORACLE="$PWD/$leaf/.native-check"
bun typecheck/kink/upstream/checked-facts/build-native.ts \
  --revision 583a8b2511f3ada84e9d10e2977b357e8bbc468a \
  typecheck/kink/name-resolution/native-check.rs "$STARSTREAM_MODULE_CHECK_ORACLE"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
"$KRS" kink coverage --corpus "$leaf" --tier 1 --depth 1
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink run --corpus "$leaf" --locked --jobs 2 --compile-workers 1
```

[Exact original tests](../../../../../../../starstream-compiler/src/typecheck/tests.rs) · [Existing accepted graph case](../../../name-resolution/qualified-events-effects/FLOW.toml)
