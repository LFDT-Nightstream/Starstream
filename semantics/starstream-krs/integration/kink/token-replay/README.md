# Token trace replay

This flow reuses the native proving harness and the source from `mint_and_attach_to_pay_to_public_key`. [Native assertion](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs)

The harness runs the compiled coordination script and captures per-instance semantic steps.
The integration adapter sends those steps, the input UTXO methods, and the input token owner indices through the existing interleaver boundary.
The native-capture peer check compares token inputs, token outputs, and the token process indices.
The replay adapter also checks equivalence of the full steps, statement, and process attribution across that boundary.

The fixture mints token 0 with storage amount 42 and attaches it to UTXO 0.
The existing Quint verifier accepts the captured transaction and rejects mutations to the token output ID, owner, storage, and finalizer interface, and removal of the token output.
The interleaver rejects an extra input token owner for this capture, which has no loaded tokens.

The KRS observer runs the same combined Starstream source through the checker and interpreter, projects the guest events, and sends the projected histories to the interleaver and Quint.
The projection binds process-local aliases when the guest receives constructor handles and when the token callback enters with its destination.
It pairs attachment entry and return with the committed ownership event, and checks the final values against the observed storage writes.
The required source peer compares the token statement and token process index with the native capture. [KRS observer](observe.ts) · [Guest projection](project-token.ts)

The required recipient peer reads `17` from the successful payment output.
The native observer reads the public storage result collected by the Wasmtime harness.
The KRS observer reads the recipient field from the live guest checkpoint after the same source invocation and successful replay. [Native storage observer](native-recipient.rs) · [Locked recipient comparison](kink.lock)

The satisfiability peer requires both original transactions and both original execution traces to satisfy the interleaving circuit.
It then clears the sole token output from each original statement, retaining the original transaction trace and roots, and compares the resulting memory check rejection.
In a separate check, it flips the low bit of the first `EnterMint` constructor word in the execution trace and compares rejection at that mint entry for a different called identity.
The native observer uses roots captured by the Wasmtime harness. The KRS observer folds its original logical instance histories through the shared event encoder.
These checks exercise the host satisfiability API. Proof generation and native/KRS commitment equality remain separate. [Native assertion](../../../../../starstream-proving-runtime/tests/runtime_e2e.rs#L101) · [Satisfiability observer](native-satisfiability.rs)

The KRS replay uses logical identities, storage values, and handle aliases.
The native snapshot retains the artifact-specific commitment values and the replay of the compiled component's ABI steps.
Loaded-token hydration and proof generation have separate obligations.
The native public ledger's transaction format and its verifier currently lack token inputs and outputs. This fixture covers the token-bearing interleaver statement.

From `semantics/starstream-krs`, with `KRS` configured:

```sh
cargo build --offline --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
cargo build --offline --locked --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
CARGO_NET_OFFLINE=true bun progress.ts run integration integration/kink/token-replay compare --locked
```
