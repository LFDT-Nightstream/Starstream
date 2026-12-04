# Lexical schemes in prelude tuple pattern bindings

This leaf uses the fifteen exact sources in [the frozen native receipt](scheme-controls-native.json).
The native observer runs the checker at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
It verifies the source and executable digests and compares ordered diagnostic module, severity and code.
The comparison covers the checker observation only.

For a positive case, the KRS adapter checks constraint collection for the original `choose` body using the `lexical-schemes` facet.
It also checks the ordered read and write carriers from the resulting receipt.
The polymorphism controls keep all uses at one declaration slot, with a distinct site per use.
The closed-record control reads two distinct declaration slots with the same structural record shape.
The fixed inner binding in the shadowing control is outside the scheme-use receipt.
Its type is checked directly by the separate negative control.

The ordinary KRS graph is a separate assertion on the same source.
The integer control with two i8 uses produces a checked graph.
Generalized uses with incompatible executable carriers require the explicit `polymorphic-lexical-carrier` publication refusal.
The four type or scope negative controls must refuse both constraint collection and ordinary graph checking with the expected reason.
An early unsupported result cannot satisfy either side of the KRS assertions.

The six direct isolated controls verified before this corpus was packaged are `dual-use`, `mutable-write-dual-use`, `integer-dual-width`, `integer-same-width`, `reachable-immutable-structured` and `reachable-mutable-structured`.
The initial eleven cases passed locked replay on the joined checker.
The expanded cases exercise a tuple containing an open Option, a closed named record, selection of a unit helper, and a rejected initializer.

The native checker accepts the exact dual-use sources, including the reachable mutable case that writes and reads a payload at different instantiated types.
Its native observation contains diagnostic outcomes rather than per-use typed AST facts.
The [original dual-use fixture](../README.md) has a separate pinned lowering failure.
Two [additional native lowering observations](guest-lowering-native.toml) append the same guest entry to the reachable immutable and mutable fixtures.
Both inputs reach the compiler's unreachable `Type::Var` branch during native lowering.
These receipts concern the derived guest inputs and remain outside the locked checker comparison.

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker and run from `semantics/starstream-krs`.

```sh
leaf=typecheck/kink/prelude-tuple-payload-let-else/known-boundaries/generalization
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
