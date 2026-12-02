# Integer inference

The native typed-program comparison checks resolved widths on declarations, references, literals, operations, and call arguments.

- `operator-widths.star` checks parameter constraints, a late assignment that narrows an earlier initializer, return constraints through nested arithmetic, independent intermediate widths, and default `i64`.
- `call-widths.star` checks that a call argument narrows an earlier local independently of the caller's return width. It also checks nested calls and arithmetic in an argument.
- `representable-limits.star` checks all four signed minima and unsigned maxima, including hexadecimal, binary, and octal spellings.

The diagnostic peer checks that incompatible operands, argument widths, assignment widths, and return widths are reported at their respective boundaries.
It also checks signed, unsigned, and defaulted literal ranges, and the precedence of unsigned negation over an out-of-range nested literal. [Diagnostic corpus](../../diagnostics-kink/integer-inference/FLOW.toml)

The general typecheck corpus already checks `i64` and `u64` arithmetic, the `i64` minimum, and scalar local assignment.
Native compiler unit tests also cover radix inference, signed minima, negative unsigned expressions, and literal range failures. [General artifact cases](../FLOW.toml) · [Native compiler tests](../../../../../starstream-compiler/src/typecheck/tests.rs#L2461)

From `semantics/starstream-krs`, with `KRS` set and the native oracle built:

```sh
"$KRS" kink emit --corpus typecheck/kink/integer-inference
"$KRS" kink compare --corpus typecheck/kink/integer-inference --locked
"$KRS" kink emit --corpus typecheck/diagnostics-kink/integer-inference
"$KRS" kink compare --corpus typecheck/diagnostics-kink/integer-inference --locked
```
