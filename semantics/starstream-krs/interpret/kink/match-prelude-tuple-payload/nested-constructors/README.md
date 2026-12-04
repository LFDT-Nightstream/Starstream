# Prelude constructors inside enum payloads

The frozen Starstream implementation and KRS receive the same source bytes.
The nested Option and Result constructors match a closed enum field reference.
Controls distinguish positional arity and constructor spelling from the type of that reference.
A user-defined enum with the same ordered structural shape supports the same constructor patterns.
Reordering its tags changes the type.
The native and KRS observers record ordered guest events.

Use the pinned native observer described in the [parent comparison](../README.md).

```sh
leaf=interpret/kink/match-prelude-tuple-payload/nested-constructors
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
