# Boolean tuple let-else

The fixtures compare the direct checker with frozen Starstream at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
They exercise one Boolean test, nested tuple projections, an irrefutable tuple, and fallback lookup through the enclosing scope.
The native compiler tests for exhaustive and non-exhaustive Boolean tuple matches remain in the [product match corpus](../finite-product-patterns/FLOW.toml).

The checker plans the initializer first, checks that the fallback exits, and then checks the tuple shape, pattern members and success continuation.
Tuple arity or a member's literal type takes precedence over a later duplicate payload name.
The success branch binds fields in the containing block. The fallback uses its child scope before those names enter it.
The checked program stores the initializer once and uses the existing Boolean product tests in a typed conditional.
An irrefutable tuple still checks the fallback statically and uses only the success body during execution.

The KINK queries check the nested Boolean scrutinee projection and four local diagnostic or scope precedences.
The shared Boolean literal type rule also has a separate mutation witness in the [Boolean record leaf](../boolean-record-let-else/hill-climb/).

The scratch Core and KRS guest probes return 42 on success and 0 on the fallback for both Boolean tuple fixtures.
The irrefutable control returns 42 or 2 from its success continuation.
The shadowing fixture's fallback resolves the outer `value = 9` in the checked program. Frozen native Core returns 0 for the same input. Its checker still accepts the fixture.

Run from `semantics/starstream-krs`. Use the completion-target module checker or build it with the pinned recipe.

```sh
leaf=typecheck/kink/boolean-tuple-let-else
export STARSTREAM_MODULE_CHECK_ORACLE="$PWD/$leaf/.native-check"
bun typecheck/kink/upstream/checked-facts/build-native.ts \
  --revision 583a8b2511f3ada84e9d10e2977b357e8bbc468a \
  typecheck/kink/name-resolution/native-check.rs "$STARSTREAM_MODULE_CHECK_ORACLE"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
```
