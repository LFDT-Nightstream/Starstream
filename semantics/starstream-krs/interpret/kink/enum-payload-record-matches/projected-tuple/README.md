# Guest execution of projected tuple patterns

The Option source covers the first enum arm, the binding of the Some payload, a missed Boolean guard, and a missed Option tag.
Its observed values are `[41, 58, -1, -1]`.
The record source covers the first enum arm, the binding of the record field, and the missed Boolean guard.
Its observed values are `[41, 58, -1]`.
The [native receipt](NATIVE-RECEIPT.json) lists the observed values and pinned executable provenance.

Set `STARSTREAM_ENUM_PAYLOAD_GUEST_NATIVE` to the frozen disclosure observer directory and run
`"$KRS" kink compare --corpus interpret/kink/enum-payload-record-matches/projected-tuple --jobs 2`.
