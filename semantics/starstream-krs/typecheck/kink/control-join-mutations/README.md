# Conditional and match result validation

Eight cases use original native source inputs. The return-path case comes from the Wasm execution suite and the other seven come from the checker. The ninth case reuses the scalar binding source from the interpreter's paired native defect corpus.
The patterns check rejection before publication of a typed program and successful publication for matching record layouts.
The mutation candidates remove the comparison with the second branch or a later arm.

Coverage admitted the checker, and all three patterns have saved witnesses.
The first run found four overlaps in the baseline checker.
The checker now makes record initializer diagnostics, tuple wildcard handling, and token callback arity disjoint.
With those guards, the locked mutation campaign killed all six authored candidates.
The original `tail_returns_on_every_path` source distinguishes the inverted divergence guard.
The original unsigned match distinguishes the inverted decimal sign guard.
The targeted mutations exercise the two conditions left undistinguished in the earlier automatic flip campaign. A renewed eight-case tier-two run distinguished 24 flips and left the wildcard guard undistinguished. The ninth case uses the bound name in its arm. That source kills the authored wildcard and binding interchange when selected alone. The automatic type-variable map-membership flip remains inconclusive. Its mutant follows an absent binding and returned indeterminate leaves on the unsigned match case. [Definedness finding](../../../docs/kink-condition-flips-definedness.md)

Run from `semantics/starstream-krs` with `KRS` set.

```sh
bun typecheck/kink/control-join-mutations/generate.ts --check
bun progress.ts run typecheck typecheck/kink/control-join-mutations coverage
bun progress.ts run typecheck typecheck/kink/control-join-mutations query
bun progress.ts run typecheck typecheck/kink/control-join-mutations run --full \
  --program typecheck::tests::if_branch_mismatch_with_integer_literal_error \
  --program typecheck::tests::if_else_record_field_order_mismatch_error \
  --program typecheck::tests::match_arms_record_shape_mismatch_error
```
