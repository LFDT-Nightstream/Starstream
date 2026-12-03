# Authorized amount execution through the ledger client

The observer extracts the original source literal from the pinned non-proving selector `authorized_amount_execution_is_checked`. The create call produces one output at balance `100` for owner `42`. Both branches use its original saved state. Denied raises `amount::authorize(42)` and aborts. The allowed spend consumes the original output and emits `amount/observed(100)` with packed byte `64` in hexadecimal. [Original workflow](../../../../../starstream-ledger/tests/proving.rs)

The KRS path checks the source, runs the guest, prepares the original output reference and assembles the allowed transaction with the actual application event. After the guest returns, the standalone UTXO scan reads the retired allocation and records a skip. The required peer checks the zero surviving outputs in the ledger transaction and in the logical scan against the pinned native transaction and statement.

The native observer also checks the retained compiled program counts, empty proof data and absent proof statistics at creation. It prepares the retained native programs with the prover disabled. Compiled program images and proof generation remain separate observations.

Run from `semantics/starstream-krs` with `KRS` configured. Set `STARSTREAM_PINNED_REPO` to use a prepared pin archive, or select a prebuilt `STARSTREAM_LEDGER_AUTHORIZATION_ORACLE`.

```sh
leaf=integration/kink/ledger-authorization
bun "$leaf/observe.ts" --materialize
bun integration/kink/handoffs/native-ledger-oracle/build-guest-workflow.ts authorization
"$KRS" kink emit --corpus "$leaf"
bun progress.ts run integration "$leaf" compare --locked --jobs 1
```
