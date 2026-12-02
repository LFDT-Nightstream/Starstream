# Callable signature recovery in module graphs

One registration pass retains resolved callable bindings, successful names in declaration order, and annotation errors.
Module exports use those bindings for the importer.
A module with rejected signatures skips body checking and publishes its available declarations for diagnostic recovery.
The graph returns the ordered module diagnostics and withholds the checked graph when any module fails.

The controls compare pinned native source checking and KRS against the same two-module inputs at Starstream revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
KRS also checks the published names, whether the failed module has a checked body, and the importer’s resolved `after` call identity.
The comparison projects error code and module in order.

| Case | Native and KRS observations |
| --- | --- |
| Successful sibling imports | The bad signature produces helper E0011. Both sibling imports resolve and the importer checks its call to `after`. The helper’s unrelated bad body is skipped. |
| Failed export import | Helper E0011 precedes importer E0037 for the failed export. The preceding import of `after` resolves. |
| Importer body recovery | Helper E0011 precedes importer E0001. |
| Repaired signature | The helper’s body produces E0001 after the signature is repaired and all callable declarations are available to the importer. |
| Two bad signatures | Two helper E0011 diagnostics precede importer E0037. KRS preserves the failing declaration names in source order. |
| Valid control | The whole graph checks after both the signature and body are repaired. |

The paired native defect has a separate locked corpus. [Native panic and KRS witness](panic/)
In the `retained-record-panic` fixture the pinned native checker exposes `Kept` to the importer, then aborts while assembling the importer at `infer.rs:733` with the dependency’s typed struct still in its accumulator.
KRS retains the `Kept` type binding, checks the importer, and reports helper E0011 as a structured signature diagnostic.
The match covers source annotation failures for callable signatures. Aggregate registration, resource member registration, and KRS-unsupported annotation forms retain their existing paths. [Native registration](../../../../../../starstream-compiler/src/typecheck/infer.rs#L627) · [Native panic](../../../../docs/semantics-review.md#native-declaration-recovery-panic)

Run from `semantics/starstream-krs` with `KRS` configured and `STARSTREAM_NATIVE_ORACLE` pointing to the pinned native diagnostic observer.

```sh
leaf=typecheck/kink/name-resolution/module-signatures
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```

To reproduce the separate native panic or KRS rejection, prepare the exact fixture request once and use the two observers.

```sh
STARSTREAM_FIXTURES="$leaf/fixtures" bun -e '
  const base = Bun.env.STARSTREAM_FIXTURES;
  const hex = async (part) => ({ $hex: Buffer.from(await Bun.file(`${base}/retained-record-panic-${part}.star`).arrayBuffer()).toString("hex") });
  console.log(JSON.stringify({ protocol: "kink-implementation/6", inputs: {
    workspace: true, entry_path: "main.star", test_name: "retained-record-panic",
    source: await hex("main"), fixture_paths: ["helper.star"], fixture_sources: [await hex("helper")],
  } }));
' > /tmp/starstream-module-signature-panic.json
bun "$leaf/observe.ts" --native-panic < /tmp/starstream-module-signature-panic.json
bun "$leaf/observe.ts" < /tmp/starstream-module-signature-panic.json
```
