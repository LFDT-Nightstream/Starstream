# Tuple binding and match patterns

All five exact native selectors passed at the pinned compiler revision and in the locked checker comparison.
The projection checks acceptance for tuple expressions, irrefutable tuple bindings, and nested binding patterns in a match arm.
The native checker reports E0056 for a tuple pattern with the wrong arity and for a tuple pattern on a scalar.
The negative control expects E0008 when a unit member pattern meets a Boolean field.

An irrefutable tuple arm reuses the tuple binding planner to validate the subject's shape and publish typed field projections.
The checker evaluates the subject once and scopes those bindings to the arm.
Literal subpatterns in tuples still need structural pattern matching and exhaustiveness checking.
The compiler snapshots retain spans and checked artifact details beyond this projection.

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun typecheck/kink/upstream/diagnostics/tuple-patterns/generate.ts --check
"$KRS" kink emit --package starstream-typecheck --definition main --corpus typecheck/kink/upstream/diagnostics/tuple-patterns
bun progress.ts run typecheck typecheck/kink/upstream/diagnostics/tuple-patterns compare --locked --jobs 1
```
