# Lexical scheme use sites

This leaf runs the checker's `lexical-schemes` definition directly on eight exact sources selected from the [native checker receipt](../scheme-controls-native.json).
The generator verifies their digests and uses the syntax package's canonical AST as the typed `PGM` input.
Each case selects the original `choose` helper.
The [parent comparison](../README.md) records frozen native diagnostics and separately checks checked-graph publication.

The two mutable cases check the ordered write and read carriers for one declaration slot, with distinct use sites.
The structured case checks that instantiation recurses through the Option payload.
The integer controls check that two reads can agree on i8 and that a later i64 use of the same slot is rejected.
Four additional controls exercise rewriting across tuple members, closed named records, selecting a unit helper, and preserving initializer rejection.

The expanded Tier 1 run reached 56 of 60 rules in the scheme and observer modules.
The [observer refusal leaf](../observer-refusals/README.md) has focused source witnesses for unresolved imports, declaration registration and result annotations.
The sole source call to `CheckedSchemeUses` is in the `Solved::Yes` arm of `ObserveSolution`.
Its `Solved::Error` arm publishes the checking problem directly, so `no_resolved_uses_on_failure` is unreachable from this source observer.

Both call sites of `InstantiateLexicalSlot` test the same active-slot membership first.
Their sites are nonnegative syntax identifiers allocated by the checker. Negative inference identifiers created during instantiation are distinct from these sites.
The two remaining open quantifier conditions concern the second occurrence of a nonexcluded representative in one normalized template.
Two source reads of a polymorphic binding produce fresh representatives. A fixture that demonstrates repeated representative identity before generalization is still needed to establish source reachability.

Run from `semantics/starstream-krs` with the configured KRS executable.

```sh
leaf=typecheck/kink/prelude-tuple-payload-let-else/known-boundaries/generalization/hill-climb
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink query --corpus "$leaf" --no-explain
"$KRS" kink coverage --corpus "$leaf" --tier 1
"$KRS" kink run --corpus "$leaf" --only reuse-one-scheme-instance --program "generated/mutable-write-dual-use.toml" --full
"$KRS" kink run --corpus "$leaf" --only generalize-integer-representatives --program "generated/integer-dual-width.toml" --full
"$KRS" kink run --corpus "$leaf" --jobs 2 --compile-workers 1
```

The two selected runs try the intended witnesses before the complete mutation campaign.
Replay the recorded query, coverage and mutation commands with `--locked` once their results are recorded.
