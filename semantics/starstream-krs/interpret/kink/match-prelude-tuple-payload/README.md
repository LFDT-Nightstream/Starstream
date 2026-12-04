# Option and Result tuple match execution

The same two authored sources run through the frozen compiler and Wasmtime and through the KRS checked graph and guest.
The Option source exercises Some under two Boolean conditions, None, and a directly inferred Some constructor.
The Result source exercises both Boolean alternatives for each of Ok and Err with different tuple orders.

Set `STARSTREAM_MATCH_PRELUDE_TUPLE_GUEST_NATIVE` to the frozen disclosure observer directory.
The adapter checks the native provenance and emits the ordered scalar events from actual execution.
