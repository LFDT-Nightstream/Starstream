# Postfix method receiver checking

The callee has the form of an immediate field or method selection followed by arguments.
The receiver may be a block that returns a concrete UTXO.
The positive control requires the checked KRS artifact to keep the receiver block and the resolved Counter method.

| Receiver or callee field | Frozen checker result |
| --- | --- |
| A block that produces a Counter with a public value method | Admitted |
| A known Boolean, a direct trap, a trap-ending block, or a conditional with two trapping tails | E0021 regardless of the unbound outer argument |
| An unbound name inside the receiver block | E0001 |
| A record field whose value cannot be called | E0029 |
| A missing record field | E0022 |

The native checker infers the field receiver and classifies its type during field access.
It checks call arguments after the callee is resolved. [Native field inference](../../../../../starstream-compiler/src/typecheck/infer.rs#L3312) · [Native call inference](../../../../../starstream-compiler/src/typecheck/infer.rs#L3754)

The KRS method planner collects receiver constraints before resolving the member.
An open receiver whose tail has a checked result uses the existing callee tail classification.
If that receiver supplies no selectable member, the checker reports the field-access error before checking the arguments.
A failure inside the receiver keeps its original diagnostic.
An accepted method call preserves the block receiver and its resolved nominal dispatch.
[Deferred method resolution](../../src/invoke.rs#L481) · [Callee tail classification](../../src/plan.rs#L1833)

The separate decision about invoking computed function values remains open. [Computed call heads](../../../docs/open-language-decisions.md#which-expressions-can-be-called)

All eight exact sources agree in a fresh locked native and KRS comparison. [Provenance](PROVENANCE.toml)

From the Starstream KRS workspace, set STARSTREAM_MODULE_CHECK_ORACLE to the frozen module checker and run the comparison.

```sh
leaf=typecheck/kink/postfix-receivers
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
```
