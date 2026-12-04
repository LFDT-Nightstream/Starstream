# Checked bindings for names shared with module helpers

Each program reads the existing source file in the [pattern lookup corpus](../README.md).
The native observer repeats the pinned checker invocation on those bytes and checks the diagnostic against the existing snapshot.
The required native view records the same E0025 as a rejection.
The KRS queries inspect the canonical single-module checked program.

| Source | Checked binding |
| --- | --- |
| `module-helper-match-name` | The arm assigns the scalar scrutinee to a local and returns that local. |
| `module-helper-tuple-pattern` | The arm captures the tuple scrutinee, binds element zero, and returns the projected local. |
| `module-helper-outer-local` | The arm returns its scrutinee binding while the same-named outer parameter remains formal slot one. |
| `module-helper-let-binding` | The continuation returns the local introduced by `let chosen`. |

All four patterns reference an ordinary module helper name.
A helper is ineligible as a pattern constant.
Precedence for genuine unqualified enum constants remains unspecified.

From `semantics/starstream-krs`, use the parent's pinned `STARSTREAM_MODULE_CHECK_ORACLE` and configured `KRS`.

```sh
leaf=typecheck/kink/name-resolution/pattern-lookup/checked-bindings
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink query --corpus "$leaf" --locked --no-explain
"$KRS" kink compare --corpus "$leaf" --locked --jobs 1
```
