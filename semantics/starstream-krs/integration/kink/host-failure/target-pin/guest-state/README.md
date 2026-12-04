# Guest state after a failed effect raise

This query uses the exact [host failure fixture](../../reentry.star) and verifies its bytes against the [target-pin receipt](../../target-pin-discrepancy.json).
The inputs come from the normal source parser and checker, with the same two guest actions as the [target-pin comparison](../README.md).

The first invocation opens the `Keep` handler scope and raises `Reject`.
At the `unhandled-effect` trap the interpreter retains zero effect scopes and has emitted zero application events.
The `healthy` invocation remains queued.
The parent leaf records native behavior at the target pin.

Run from `semantics/starstream-krs` with the configured `KRS`.

```sh
leaf=integration/kink/host-failure/target-pin/guest-state
bun "$leaf/generate.ts"
"$KRS" kink emit --package starstream-interpret --definition run --corpus "$leaf"
"$KRS" kink query --package starstream-interpret --definition run --corpus "$leaf" --full --no-explain --locked
```
