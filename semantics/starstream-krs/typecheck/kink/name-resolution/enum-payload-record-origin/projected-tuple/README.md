# Projected tuple patterns in declared enum matches

The declared enum payload supplies the layout for each tuple member.
A nested record constructor retains its written name for matrix coverage.
A nested Option constructor retains its tag and checked payload bindings.
Both project from the tuple captured by the outer enum arm.

The native checker comparison covers admitted arms, an incomplete match (E0027), a redundant row (E0028), an invalid constructor arity (E0024), and an unknown record field (E0018).
The [native receipt](NATIVE-RECEIPT.json) binds exact source and executable digests.
The [baseline receipt](BASELINE-RECEIPT.json) records the two exact source cases before the checker published graphs for them.

The [guest comparison](../../../../../interpret/kink/enum-payload-record-matches/projected-tuple/FLOW.toml) observes first-match order and binder values.

From the Starstream semantics workspace, set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker and run
`"$KRS" kink compare --corpus typecheck/kink/name-resolution/enum-payload-record-origin/projected-tuple --jobs 2`.
