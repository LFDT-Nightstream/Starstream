# Local scheme generalization

The two polymorphic witnesses preserve the exact inputs from the checker investigation.
The immutable declaration instantiates one `Option::None` binding as `Option<i64>` and `Option<bool>`.
The mutable declaration assigns `Some(7)` and then reads the same binding as `Option<bool>`.
The two annotated controls give each binding one concrete type.

Three report-only snapshots preserve the KRS checker result, pinned native source checking, and pinned native component validation.
The source comparison reports the split on the two polymorphic witnesses.
Pinned native accepts both at source checking and rejects both in core lowering, where the unresolved initializer variable has no representation.
The concrete controls reach successful Wasmtime component validation.
The warm observer checks an absent export after validation so it stops before invoking a function.
Runtime behavior and a prospective language value restriction remain separate decisions.

| Case | Native source check | Native component stage | KRS source check |
| --- | --- | --- | --- |
| `immutable-dual-use` | Accepted | Core lowering rejected initializer at bytes 20–32 | `assignment-mismatch` |
| `mutable-mismatched-read` | Accepted | Core lowering rejected initializer at bytes 29–41 | `assignment-mismatch` |
| `immutable-monotype` | Accepted | Validated | Accepted |
| `mutable-monotype` | Accepted | Validated | Accepted |

The two rejected initializers report `unknown core lowering for Var(TypeVarId(3))`.
The mutable monotype also checks the closed enum local type. A separate runtime corpus reads back the value after assignment. [Mutable enum readback](../../../../../../interpret/kink/mutable-enums/README.md)

The native reference revision is `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Use the pinned oracle's `--disclosure-warning-diagnostics` mode for the source check.
Use the pinned `--ordinary-helper-exports` mode for the component check. [Native component observer](../../../../../../interpret/kink/graph/exports/ordinary-helper/native.rs)
Set `STARSTREAM_NATIVE_ORACLE` and `STARSTREAM_NATIVE_COMPONENT_ORACLE` to those pinned executables.
Run from `semantics/starstream-krs`.

```sh
leaf=typecheck/kink/upstream/diagnostics/open-prelude-values/generalization
bun typecheck/run.ts --entry "$leaf/fixtures/immutable-monotype.star" >/dev/null
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```

To reproduce just the native component observation, pass the fixture bytes through the same observer without KRS.

```sh
for case in immutable-dual-use mutable-mismatched-read immutable-monotype mutable-monotype; do
  STARSTREAM_FIXTURE="$leaf/fixtures/$case.star" bun -e '
    const path = Bun.env.STARSTREAM_FIXTURE;
    if (!path) throw new Error("Missing fixture path");
    const source = { $hex: Buffer.from(await Bun.file(path).arrayBuffer()).toString("hex") };
    const entry_path = path.split("/").at(-1);
    console.log(JSON.stringify({ protocol: "kink-implementation/6", inputs: { entry_path, source } }));
  ' | bun "$leaf/observe.ts" --native-component
done
```
