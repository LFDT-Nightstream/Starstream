# Concrete UTXO borrows through nested helpers

Two controls pass the owner's concrete `Meter` handle through `choose` and `leaf`.
Only the chosen branch increments the resource, by 3 or 5 respectively.
After the helpers return, the owner reads the updated resource.
Pinned native Starstream and KRS both return normally and emit `[13, 13]` or `[15, 15]`.
A third control leaves the retirement branch untaken and the owner reads 10.
The native observer checks that each control has one undropped UTXO with all three method registrations.
KRS queries check the same handle's ordered method entries and live storage.

The fourth test takes the retirement branch.
`finish_if` forwards the handle to `finish_leaf`, which calls `Meter::finish`.
The constructor resumes from its final yield, and the owner tries to call `Meter::get` after emitting 81.
KRS observes retirement of handle 0 and traps at the getter with `unavailable-resource-method`, emitting only `[81]`.
Pinned Starstream returns and emits `[81, 10]` even though its context reports `dropped: true` and no methods.
The language specification states that public methods obey UTXO lifetime rules. [UTXO lifetimes](../../../../../../docs/language-spec.md#utxo-methods-and-coroutine-lifetimes)
The pinned typed UTXO method dispatcher resolves the borrowed resource-table entry and calls the concrete component export without consulting its context's advertised methods. [Typed method dispatch](../../../../../../starstream-runtime/src/lib.rs#L705)

The required native snapshot records the completed call, events and dropped context.
The optional outcome comparison exposes the discrepancy.
The getter here is a Starstream source method call through the owner's handle.
The control cases exercise concrete arguments and scope exit, leaving general alias or affine analysis outside this witness.

Run from `semantics/starstream-krs` with `KRS` configured.
The native observer defaults to the pinned embedded-test binary at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Set `STARSTREAM_NESTED_BORROW_ORACLE` to use another location for that pinned binary.

```sh
leaf=interpret/kink/graph/nested-borrow
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 1
"$KRS" kink query --corpus "$leaf" --full --no-explain --locked
```
