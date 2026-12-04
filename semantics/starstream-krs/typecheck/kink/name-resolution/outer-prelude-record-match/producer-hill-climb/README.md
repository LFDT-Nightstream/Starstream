# Mixed and deep record producer checks

This direct checker corpus uses the exact mixed Result tuple/record and deep record-valued Option fixtures.
The [mixed](../mixed/NATIVE-RECEIPT.json) and [deep](../deep/NATIVE-RECEIPT.json) receipts identify the original source bytes and frozen native checker outcomes.
The new deep obstruction puts a broad Option field pattern before a specific Some record.
The frozen checker reports E0028 on that input.
Both negative ordering controls also check that the standalone checker publishes no typed program after rejection.

The closed-tuple mutation preserves the solved layout and drops its projected tests, incorrectly covering the missing Ok remainder.
The nested field mutation keeps the executable Option layout and uses the aggregate field label as the payload's record name.
The original producer-removal probes were undecided on their selected sources with a `short-circuit-reading` limitation.

```sh
leaf=typecheck/kink/name-resolution/outer-prelude-record-match/producer-hill-climb
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink query --corpus "$leaf" --locked
"$KRS" kink run --corpus "$leaf" --jobs 1 --compile-workers 1 --locked
```
