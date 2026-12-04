# Fixed tuple constructor binding guests

Six guests compare ordered events across closed enum constructors under tuple bindings.
They exercise selected payload values, a failed inner tag, a failed Boolean guard, a failed enclosing tag, mutable payload bindings, and irrefutable single-tag plain let.
The [checker receipt](../../../../typecheck/kink/enum-payload-record-bindings/fixed-tuple-constructors/NATIVE-RECEIPT.json) pins the source and executable digests.

From the Starstream semantics workspace, set `STARSTREAM_ENUM_PAYLOAD_GUEST_NATIVE` to the pinned disclosure observer and run
`"$KRS" kink compare --corpus interpret/kink/enum-payload-record-bindings/fixed-tuple-constructors --jobs 2`.
