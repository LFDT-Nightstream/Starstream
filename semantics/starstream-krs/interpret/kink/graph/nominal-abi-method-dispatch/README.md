# Concrete ABI method dispatch

Both implementations of `pulse` have the same source name and distinct bodies.
The native checker comparison establishes that the first ABI in the yield list supplies the concrete method signature.
`IntStep.pulse(7)` returns `100 + 7` and `BoolStep.pulse(true)` returns `200`.
The observer checks the ABI declaration chosen by the checker and the value emitted by the linked interpreter.

These are KRS guest witnesses for nominal linking.
The frozen compiler's component encoder refuses the related native order controls because of duplicate `pulse` exports.
[Checker comparisons and native component evidence](../../../../typecheck/kink/name-resolution/transitive-abi-method-visibility/README.md)
