# Native harness assertions and their KRS evidence

The native census and the current KRS comparisons use different pinned Starstream revisions. The [native baseline](native-baseline.toml) records both, and the [migration inventory](kink-upstream-migration.toml) identifies each observation. The table names remaining assertions at target `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`.

| Native selectors | Independent KRS observation | Remaining assertion |
| --- | --- | --- |
| `coordinator_calls.rs` repeated and nested calls | Seven histories, six ordered call and receive pairs, exact root replies, and logical finalization in allocation order | The original execution and transaction SAT checks also reject a flipped commitment for each coordinator. |
| `coordinator_calls.rs` caller handler invoking another script | Three histories, two calls, handler ownership, scope closure, and logical finalization in allocation order | The original circuit checks SAT and per-instance commitment tampering. |
| `effect_stack_walk.rs` enclosing handler and constructor-raised effect | Ordered skip and handler entry, distinct instance histories, and resume ownership. Both exact Quint inputs agree with live KRS on the skipped scope's owner, registered effect, and eight routed effect owners per fixture. Removing the first skip in the original handler trace rejects the next handler entry in Quint. | The numeric skipped-frame index is visible in Quint. Native Wasm constraints and transaction SAT, including circuit rejection after removing the first skip action, remain pending. [Effect-scope replay](../integration/kink/effect-scope-walk/quint/README.md) |
| `effect_values.rs` wide and scalar-width arguments | Checked signatures, final storage, and all 24 independently encoded phase roots. The exact wide execution passes standalone Quint. Each original unit substitution retains the execution prefix and disables its next action. | The native Wasm constraints and circuit SAT and tamper checks remain separate from the logical replay. [Effect root comparisons](../interpret/kink/effect-values/README.md) · [Wide logical tamper replay](../interpret/kink/effect-values/quint/README.md) |
| `runtime_e2e.rs` raising after handler scope pops | Exact tracing failure and a separate KRS scope-lifecycle comparison and query | The upstream assertion requires the tracing failure to contain `effect not handled`. The pinned native adapter checks that text. |
| `snapshots.rs` single-file and multifile wrappers | Forty normalized ASTs, 48 checked signature or diagnostic comparisons, eight workspace graphs, and scoped embedded execution | Open typed-expression and exact diagnostic-label observations, native algorithm and formatting evidence, and parked Wasm output. [Wrapper assertion inventory](wasm-snapshot-assertion-audit.md) |
| `proving.rs` external Score UTXO | Exact provider digest lookup, one provider-owned output, and two nonempty logical histories agree with checked source companions for the attested binaries | The native snapshot separately verifies the physical engine traces and output storage bytes. General binary execution remains outside this fixture-specific comparison. The upstream selector uses no prover. [Exact scoped dispatch](../integration/kink/ledger-external-score/linked-dispatch/README.md) |
| `proving.rs` stored signer proof | Exact CI proof inputs, signer 17, statement and trace binding, and the missing-signer logical rejection | The release CI test verifies the original spend proof and rejects the same proof after clearing required signers. |
| `runtime_e2e.rs` execution from detached token storage | The original token is the second entry argument and the same token process produces the setter and getter words for 0 and 1. The parent peer compares its execution replay. | The saved native release assertion covers satisfiability against the event commitments. Full transaction replay of a separate attached-token transfer remains open because the pinned interleaver has no detach transition. [Entry and storage](../integration/kink/loaded-token-replay/entry-storage/README.md) |
| `runtime_e2e.rs` minted-payment proof round trip | Exact CI proof inputs and independently compared token runtime, replay, and finalization observations | The release CI test with `proof-tests` generates and verifies the proof against the original statement and verification data. |

The coordinator adjunct replays four captured histories and the three altered entry or callee identities with pinned Quint. It reconciles the actual finalization cursor with 13 KRS allocations and returns. It uses the captured entry and empty transaction I/O for these coordinator-only cases. [Coordinator finalization replay](../interpret/kink/coordinator-calls/finalization/README.md) · [Interleaver package](../../starstream-interleaving-krs/README.md)

The repository runs native proving tests in release CI. Saved registration and exact input digests make the handoff rerunnable. Local guest, trace, and statement agreement records the observations those stages own. [Proof input corpus](../integration/kink/proof-inputs/) · [Progress report](progress.html)

The checked-in Build workflow at the target pin has its test steps commented out. The other workflow runs Quint tests and simulation. Neither defines a release proof job. The two target proof selectors have been registered as inputs and remain pending execution. [Pinned workflow paths](../../../.github/workflows/)

The release CI commands for the two pending selectors use the exact target checkout and lockfile.

```sh
cargo test --locked --release -p starstream-ledger --test proving \
  pay_to_public_key_spend_proves_the_stored_signer -- --ignored --exact
cargo test --locked --release -p starstream-proving-runtime --features proof-tests --test runtime_e2e \
  proving::minted_payment_proof_round_trip -- --ignored --exact
```
