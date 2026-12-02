# Unit and Boolean product match patterns

A product match uses the existing tuple binder to check shape and resolve names.
The match context also records Boolean tests at tuple element paths.
Unit has one value and only constrains its member type.
Wildcards and names leave the corresponding values unconstrained.

Coverage starts with a single unconstrained region.
Each arm subtracts the region matching its Boolean tests.
An arm that intersects none of the remaining values is redundant.
A remaining region after the final arm makes the match non-exhaustive.
The algorithm splits regions on tested paths and leaves wildcard positions undecided.

The checked body stores the scrutinee once, projects Boolean fields from that value, and tries arms in source order.
The selected arm initializes its own pattern bindings.
The braced arm body retains its lexical scope.

The comparison includes the exact three original selectors for exhaustive unit, exhaustive Boolean tuples and non-exhaustive Boolean tuples.
Controls cover overlap, arms covered by one or several previous arms, wildcard after complete coverage, pattern type and tuple arity errors, binding shadowing, nested unit and Boolean products, and a twenty-field tuple testing just one position.
The existing unit redundancy and irrefutable tuple selectors are regression controls.

All 19 cases passed native comparison and were comparable in the Tier 1 checkpoint.
The pattern query hit eight named checks for coverage, redundancy, literal typing, and tuple arity.
Each of the four authored mutants was killed by its first candidate. The witnesses distinguish residual complements, matching prefixes, incompatible regions, and equal field indices at different nested paths.

The static corpus compares acceptance and diagnostic families.
Separate scratch guest probes make the accepted functions script exports.
They check both unit functions, all four Boolean tuple inputs, overlap in source order, nested field projection, and an arm local that shadows its pattern binding.
Ordinary let uses its existing irrefutable binding rules.
The separate plain `let (true, value) = pair;` probe remains unsupported in KRS and produces E0057 in native Starstream.
Literal and nested variant patterns and value-position match expressions have separate obligations.
Tuple parameters with unit members still stop at the prior signature eligibility rule, which shares the stored-value restriction.
The nested-unit controls construct the product in the scrutinee, as the original unit selector does.

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun progress.ts run typecheck typecheck/kink/finite-product-patterns compare --locked
"$KRS" kink coverage --corpus typecheck/kink/finite-product-patterns --tier 1 --depth 1
bun progress.ts run typecheck typecheck/kink/finite-product-patterns query --locked
bun progress.ts run typecheck typecheck/kink/finite-product-patterns run --locked --jobs 2 --compile-workers 2
```
