# Original binding and literal patterns

The four pinned native test sources run without wrappers.
All eight direct calls passed locked replay against the native core Wasm observer.
They cover irrefutable tuple binding, the matched and unmatched branches of a literal let-else, the unit pattern, and narrow integer patterns including a literal above the signed 32-bit maximum.

The checker publishes literal let-else as a typed equality branch.
It validates the subject and the literal at the same type, requires the fallback to diverge, and checks the successful continuation.
The existing interpreter evaluates the subject and chooses one branch.
Named variant let-else and tuple patterns in match arms require additional checking.

Use the native core observer from the [checked integer corpus](../overflow/checked-widths/README.md).
Run from `semantics/starstream-krs` with `KRS` and `STARSTREAM_NATIVE_LEDGER_ORACLE` set.

```sh
bun interpret/kink/let-patterns/generate.ts
"$KRS" kink emit --package starstream-interpret --definition run --corpus interpret/kink/let-patterns
bun progress.ts run interpret interpret/kink/let-patterns compare --locked --jobs 1
```
