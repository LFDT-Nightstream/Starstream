# Disclosed record field execution

The checked guest and pinned Core Wasmtime both call the same `select(i64)` export on the exact source.
The function constructs a record, discloses it, and reads its field.
Both peers return 42 for input 42.
