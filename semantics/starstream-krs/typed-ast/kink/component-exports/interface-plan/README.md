# Coordinator export name plan

The planner takes the checked program for one component entry and reuses the existing coordinator export collection and component spelling rule.
It returns the ordered coordinator exports when their spellings are unique.
A rejection retains every conflicting checked declaration identity, with groups ordered by first appearance and declarations in source order.
The control with a helper and a coordinator sharing a component spelling checks that the helper stays outside this export set.

The original checked fixture contains `fooBar` and `foo_bar`, both exported as `foo-bar`.
The pinned native probe checks the exact source digest and observes rejection of the same spelling after native source checking.
It also verifies two distinct raw core function indices and zero native source labels.
The native diagnostic's offset refers to component metadata.
The independent KRS query names both checked declarations and records `Unlocated` for their source origins.
The current checked script declarations have no byte ranges.
The KRS planner runs directly on checked terms and has no emitter dependency.

The exact duplicate case kills the mutation that drops the later declaration. The two-group control kills the mutation that reverses collision group order.

This covers coordinator names in one checked component.
A complete component interface needs its rules for resource, type and interface export names.
The parent corpus continues to compare the raw export spelling multiset independently.

Use the existing `starstream-pinned-export-collision-probe` matching native source revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.
Set `STARSTREAM_NATIVE_EXPORT_COLLISION_ORACLE` to its absolute path if it is outside the usual native oracle target.
Run from `semantics/starstream-krs`.

```sh
leaf=typed-ast/kink/component-exports/interface-plan
bun "$leaf/prepare.ts" --check
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
"$KRS" kink query --corpus "$leaf" --lock "$leaf/kink.lock" --locked --no-explain
```
