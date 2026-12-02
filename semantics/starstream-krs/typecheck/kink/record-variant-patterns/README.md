# Record payload variant patterns

A record variant arm resolves each source label in the selected variant's declared payload.
The declaration supplies the payload index and type.
Puns and explicit aliases bind through the same local binder as positional variant fields, and a wildcard consumes its label without declaring a local.
The checker tracks consumed labels independently of the names bound in the arm.
The braced arm body opens a child scope, and a local in that body can shadow the pattern binding.

The two original compiler cases `enum_struct_pattern_punning` and `exhaustive_match_with_struct_payload` already agreed before this change.
Controls exercise the additional behavior with reversed labels and different payload types.
Scope controls cover record, tuple, wildcard, and whole-value binding arms with statement results.
The checker distinguishes unknown labels, repeated labels, missing labels, and repeated local names.
An empty label list is accepted for an empty record payload.

The comparison checks acceptance and diagnostic families.
Literal payload tests, nested patterns and ordinary record destructuring have separate checker and exhaustiveness obligations.

The whole source AST for each original selector also agrees with the pinned native parser in an independent scratch observation.
The reordered alias runtime probe passes an integer and Boolean payload in declaration order.
The checked artifact identifies the Boolean as payload index 1 and the integer as index 0 even though the arm binds the Boolean first.
The guest returns 42 for the payload `[42, true]` and 0 for `[17, false]`.
The separate record, tuple, wildcard and whole-value body probes return the declared local result 8.

Run from `semantics/starstream-krs` with the native oracle built and `KRS` set.

```sh
bun progress.ts run typecheck typecheck/kink/record-variant-patterns compare --locked
```
