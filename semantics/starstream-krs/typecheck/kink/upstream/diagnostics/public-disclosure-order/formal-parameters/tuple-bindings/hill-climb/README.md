# Public tuple disclosure mutations

These two cases exercise the checked body directly and compare outcome, reason and the warning sidecar.
`private-unused-product-element` requires disclosure before a public tuple declaration can discard a private element.
`public-product` requires two redundant-disclosure warnings from the projected scalar slots.

The tuple initialization rule applies unconditionally.
The projected-member rule's condition checks duplicate binding names.
The two authored mutations change the visibility argument at each call site while retaining the rest of the rule.
The slot mutation is observable in the warning sidecar and the initializer mutation is observable in the refusal.

Run from `semantics/starstream-krs` with the configured KRS:

```sh
leaf=typecheck/kink/upstream/diagnostics/public-disclosure-order/formal-parameters/tuple-bindings/hill-climb
krs kink query --package starstream-typecheck --definition main --corpus "$leaf" --full
krs kink run --package starstream-typecheck --definition main --corpus "$leaf" --jobs 2 --compile-workers 2
krs kink run --package starstream-typecheck --definition main --corpus "$leaf" --jobs 2 --compile-workers 2 --locked
```
