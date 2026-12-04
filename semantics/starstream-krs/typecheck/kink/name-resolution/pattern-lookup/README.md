# Module helper names in lexical patterns

Pinned Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` registers ordinary functions in the namespace value table.
Pattern inference tries every value in that table as a pattern constant.
A helper therefore triggers E0025 in a bare match arm, a nested tuple pattern, a match arm with a same-named outer parameter, and a `let` pattern.
Native exhaustiveness recognizes typed constants only as enum constructors.
A helper used as both scrutinee and pattern can reach its non-enum panic. [Function registration](../../../../../../starstream-compiler/src/typecheck/infer.rs#L1360) · [Pattern recognition](../../../../../../starstream-compiler/src/typecheck/infer.rs#L1798) · [Exhaustiveness](../../../../../../starstream-compiler/src/typecheck/exhaustiveness.rs#L731)

An ordinary helper is ineligible as a pattern constant.
A bare identifier in these four fixtures binds the matched value. The [checked-binding leaf](checked-bindings/README.md) pairs each native diagnostic with a direct KRS query that identifies the installed binding and the use that reads it.
Precedence for genuine unqualified enum constants remains unspecified. The language specification documents unqualified bindings and shows qualified enum constructors in refutable patterns. [Source patterns](../../../../../../docs/language-spec.md#statements) · [E0025](../../../../../../docs/errors/E0025.md)

The checkers agree when the pattern binding is renamed, when an ordinary expression reads a parameter that shadows the helper, and when a sibling match arm tries to read another arm's binder.
The four original E0025 snapshots and advisory comparisons preserve the pinned behavior.
The [scoped block corpus](../../scoped-blocks/FLOW.toml) covers ordinary scoping.
The original upstream `unknown_variable_error` and `redeclaration_error` have [diagnostic coverage](../../upstream/diagnostics/batched/FLOW.toml), and `irrefutable_let_pattern` and `nested_tuple_pattern_binds_inner_types` have [checked type and binding facts](../../upstream/checked-facts/README.md).
The seven inputs in this leaf are derived controls.

Run from `semantics/starstream-krs`. Build the existing narrow pinned module observer or supply a verified executable at `STARSTREAM_MODULE_CHECK_ORACLE`.

```sh
leaf=typecheck/kink/name-resolution/pattern-lookup
bun typecheck/kink/upstream/checked-facts/build-native.ts \
  typecheck/kink/name-resolution/native-check.rs "$STARSTREAM_MODULE_CHECK_ORACLE"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked
```
