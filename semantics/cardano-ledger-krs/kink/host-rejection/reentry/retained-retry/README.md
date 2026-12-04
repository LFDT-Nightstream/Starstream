# Retry with the retained Cardano reply

The two peers use the original [Cardano context source](../../../context.star), selected export `height_value`, and reply fixture from the [parent corpus](../README.md).
The embedding refuses the extra argument before guest entry.
The next well-formed invocation uses the preserved reply, makes one `block-height` request and returns `i64` 17, leaving the reply queue empty.

The KRS peer checks that the refusal produces no guest instance or application observations and leaves the invocation and reply queues unchanged apart from the refused action.
It passes the actual retained queues to the normal guest driver and checks entry, request, reply and return on the same logical coordinator activation.
The native observer uses the original same-instance retry and validates the signed 64-bit carrier.
The [separate native snapshot](../snapshots/cardano-native-same-store-retry/host/cardano-admission-failure-and-recovery.json) records same-Store identity and the behavior after an entered guest traps.

Use the native observer attested in the [completion-target receipt](../completion-target.toml).
From `semantics/starstream-krs` with `KRS` configured, run the following commands.

```sh
leaf=../cardano-ledger-krs/kink/host-rejection/reentry/retained-retry
export STARSTREAM_CARDANO_REENTRY_ORACLE=/path/to/pinned/native-oracle
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --locked --jobs 1
```
