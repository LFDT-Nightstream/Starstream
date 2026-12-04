# Unconstrained prelude payloads in the frozen compiler

These sources are separate native observations at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The pinned module checker accepts each source with no diagnostics.

| Source | Native lowering result |
| --- | --- |
| `option-none-inferred-guest.star` | Exit 101, unreachable `Type::Var` in `starstream-to-wasm/src/lib.rs:1224` |
| `option-none-binding-conflict-guest.star` | Same exit 101, after checking the unconstrained pattern-bound name as both bool and i64 |
| `option-none-unresolved-guest.star` | Same exit 101, with both tuple members wildcards |
| `result-direct-unannotated-guest.star` | Exit 1, three `unknown core lowering for Var(TypeVarId(1))` errors at source offsets 105–116 |

The pinned checker's `bind_pattern_identifier` generalizes free type variables in a pattern binding.
Integer-constrained variables are excluded from generalization.
The KRS payload rule uses the existing lexical place and type references without selecting a default for unbound variables.
The exact dual-use source has no imports. The same bound name initializes a Bool and supplies the i64 tail. The earlier monomorphic KRS checker reported `return-mismatch` after the first use constrained the place. The scheme checker observations and the executable publication boundary are covered in the [lexical scheme leaf](generalization/README.md).
The frozen checker rejects the i64 tail with E0009 when the tuple annotation fixes the binding to Bool, and rejects the Bool initialization with E0003 when the annotation fixes it to i64.
The frozen checker generalizes the binding after unifying the tuple pattern, then instantiates the scheme at each lexical read or assignment.
Additional native controls also admit independently instantiated uses of mutable bindings and preserve the width of an integer-constrained binding.
A checked-artifact comparison needs to observe the use-site types before choosing an executable representation for each storage slot.
The known native lowering failure remains a separate observation.
[Exact paired controls](generalization/native.json)

The wider [scheme controls](generalization/scheme-controls-native.json) also exercise reachable `Option` payloads, lexical shadowing and the integer-width restriction.
In the reachable mutable control, the checker accepts a write followed by reads at independently instantiated types.
These controls record static admission and diagnostic codes at the frozen pin.

The frozen literal-driven control in the [guest leaf](../../../../interpret/kink/prelude-tuple-payload-let-else/fixtures/option-none-literals-guest.star) supplies both member constraints and emits `-19`.
The integer literal follows the usual default to i64.

To reproduce from this directory, use the pinned module-check executable and pinned disclosure observer.

```sh
for source in *.star; do
  "$STARSTREAM_MODULE_CHECK_ORACLE" "$source" "$PWD"
  "$STARSTREAM_PRELUDE_TUPLE_PAYLOAD_GUEST_NATIVE/observe-disclosure" "$PWD/$source" test Observe
done
```
