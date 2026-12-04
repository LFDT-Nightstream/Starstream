# Fixed tuple constructor patterns in enum bindings

The checker compares 28 exact sources with the pinned Starstream module checker.
They cover inferred and annotated bindings, closed Option and named enum constructors, nested tuples, and field binding order.
Negative controls cover refutability, fallback scope and divergence, subject type, literal type, and constructor arity.

The [native receipt](NATIVE-RECEIPT.json) records each source digest, ordered diagnostics and any guest events.
The [guest comparison](../../../../interpret/kink/enum-payload-record-bindings/fixed-tuple-constructors/FLOW.toml) reuses these source files.
The [ordinary tuple constructor corpus](../../tuple-let-else-modes/constructors/README.md) covers the unwrapped binding.

From the Starstream semantics workspace, set `STARSTREAM_MODULE_CHECK_ORACLE` to the pinned module checker and run
`"$KRS" kink compare --corpus typecheck/kink/enum-payload-record-bindings/fixed-tuple-constructors --jobs 3`.
