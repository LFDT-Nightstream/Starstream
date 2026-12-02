# Nested variant pattern coverage

The corpus compares checker acceptance and diagnostic families with the pinned native compiler at `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. The `match_expression` row uses the exact `starstream-to-wasm/tests/inputs/match_expression.star` bytes. Controls distinguish a missing nested tag after every outer tag was mentioned, useful and redundant broader rows, correlations between two payload fields, structural enum equality, and tuple field arity. A nested record payload and the Boolean product controls exercise the existing field binders and the shared coverage operation.

The native peer uses the graph-check mode of the native oracle. The supplied bytes were also checked with the standalone checker from the target pin, which agreed on the phase and diagnostic codes for all 17 fixtures. Set `STARSTREAM_NATIVE_ORACLE` for the scoped replay.

```sh
"$KRS" kink compare --package starstream-typecheck --definition main --corpus typecheck/kink/nested-variant-patterns --jobs 1 --output json
"$KRS" kink compare --package starstream-typecheck --definition main --corpus typecheck/kink/nested-variant-patterns --jobs 1 --output json --locked
```

The checker handles nested ordinary unit, tuple and record enum variants with closed variant types. Nested prelude constructors and mixed scalar or tuple tests inside enum payloads require extending the binder. Nested patterns in let or let-else use the existing refutability and fallback path and remain outside this comparison.
