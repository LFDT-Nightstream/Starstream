# Named and unit enum variants

The checked artifact for `match-named-variant.star` retains both case indices.
The `Invoice` payload keeps `amount` and `fee` in declaration order, and the matching arm binds those fields to separate local slots.
`Waived` has an empty payload and introduces no locals. [Source fixture](../../../interpret/kink/fixtures/control-flow/match-named-variant.star)

The native diagnostic peer checks acceptance of that source and agreement on four invalid neighbors.

| Case | Native diagnostic |
| --- | --- |
| Missing unit arm | `E0027`, non-exhaustive match |
| Missing named payload field | `E0020`, missing field |
| Unknown named payload field | `E0018`, unknown field |
| Reference to a sibling arm's local | `E0001`, unknown name |

The current native typed-artifact observer reports `expression is outside the typed artifact observation` for this fixture.
The artifact queries inspect the KRS output directly, and the diagnostic projection uses the native checker. [Diagnostic corpus](../../diagnostics-kink/named-variants/FLOW.toml)

From `semantics/starstream-krs`, with `KRS` set and the existing native oracle built:

```sh
"$KRS" kink emit --corpus typecheck/kink/named-variants
"$KRS" kink query --corpus typecheck/kink/named-variants --locked
"$KRS" kink emit --corpus typecheck/diagnostics-kink/named-variants
"$KRS" kink compare --corpus typecheck/diagnostics-kink/named-variants --locked
```
