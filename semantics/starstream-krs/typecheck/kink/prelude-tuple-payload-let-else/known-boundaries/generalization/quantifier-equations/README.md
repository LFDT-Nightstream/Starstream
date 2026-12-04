# Repeated representatives in lexical scheme equations

The KINK query conditions call the existing `generalizeType` and `instantiateType` equations in the emitted lexical-schemes definition.
The observer's existing unit-helper source supplies the initialized query state.
The repeated representative is introduced in the closed equation input in the pattern condition.
These patterns witness the checker equations at that typed input.
The named catchall discrepancy reached a repeated representative before the checker opened a lexical scheme for the catchall.
After the fix, those two reads instantiate separate representatives. The equation tests still exercise the repeated lookup directly. [Named catchall source cases](../match-catchall/README.md)

The template has representatives `[17, 17, 23]` with an empty environment and substitution.
The quantified map must be `{17 ↦ 0, 23 ↦ 1}`.
Instantiation at site 7 must yield `[-57, -57, -72]` and at site 8 it must yield `[-73, -73, -90]`.
The negative pattern excludes assigning a fresh representative to each occurrence at site 7.

All four claims held in joined locked run `5718673e-6c5f-4c48-b767-51a4c6276a1e`.
The report SHA-256 is `e4ba26a551532812e7834f260aa71b2333a817340e0f6cee11a870d1d9ead76c`.

From `semantics/starstream-krs`, set `KRS` to the pinned executable.

```sh
leaf=typecheck/kink/prelude-tuple-payload-let-else/known-boundaries/generalization/quantifier-equations
"$KRS" kink query --package starstream-typecheck --definition lexical-schemes --corpus "$leaf" --no-explain --locked
```
