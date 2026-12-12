# Architecture handoff cases

[The handoff flow](FLOW.toml) uses the same sources as the canonical [syntax corpus](../../../syntax/kink/FLOW.toml) and [checked graph corpus](../../../typecheck/kink/graph/FLOW.toml).
The native oracles are provisional references for the component interface, guest execution, transaction construction, and replay.
A disagreement with the native ledger is evidence to investigate, especially while its runtime and tracing interfaces are evolving.

## Inputs

The [workspace](fixtures/) has two contract entries and a private helper module.
The root uses the helper inside an imported call inside an arithmetic expression.
The imported export executes twice in each successful run.
Static rejection checks for incompatible imported arguments live in the [typecheck graph corpus](../../../typecheck/kink/graph/FLOW.toml).

For transaction cases, the input vector is the root's seed followed by the two setup values.
The native observer invokes the setup script separately for each value in fresh stores.
The two resulting snapshots become two genesis-indexed references for the fixture client.
The root receives the seed and those two references as arguments.
The three seeds select the source paths for A surviving, B surviving, and a trap in the second imported call.
The flow contains source and parameters. KINK snapshots record the reviewed native captures.

## Package ownership

| Owner | Interface | Evidence from this fixture |
| --- | --- | --- |
| `syntax/` | Parsed programs and a dependency-ordered source graph with distinct declared contract entries | Native module discovery sees the root, the callee, and the helper |
| `typecheck/` and `typed-ast/` | Checked bodies, typed call expressions with resolved targets, import target kinds, and source origins | The checker observes the nested local and imported call, and reports the incompatible argument |
| `emit-wasm/` | Core module, packaged component interface, and import linkage for each selected contract | The native component interface shows the imported coordinator and resource ABI |
| `interpret/` | Selected export, evaluated arguments and hydrated handles in, with a return or trap, resource changes and ordered instance observations out | Native execution supplies the guest outcome and available native trace |
| `starstream-ledger-krs/` | Ordered input references, backend-specific hydration through the host, and transaction outputs whose lineage refers to input indices | The native client records the loaded inputs and constructed transaction fields |
| `integration/` | A projection from guest observations and loaded inputs into the existing interleaver | The observer returns separate per-instance histories, process attribution, transaction steps, and the statement when capture succeeds |

## Shared contracts for the first pass

The fields below define the handoffs for package work.
The examples identify inputs and comparison fields. The native flow will supply the observed values after capture and review.

### Source graph and checked linking

`syntax/` produces a source graph with dependency-ordered modules, workspace-relative module IDs, source import edges, and declared contract entries.
`typed-ast/` owns the checked vocabulary. `typecheck/` produces the vocabulary or a diagnostic outcome.

- A declaration ID is scoped by module, declaration kind and qualified name. A selected entry names a declared contract and an export.
- A resolved import records its source occurrence, local binding, target kind and target identity. The target is a language declaration for a local helper or separate contract export, an artifact reference and export for a Wasm library, or a WIT interface and function for a host call. The resolved signature and capabilities travel with the binding.
- A checked call remains an expression with a resolved target, typed arguments in evaluation order, result type and source origin. The interpreter and emitter each choose where to put intermediate results and how to resume execution. A packaged component digest is supplied at linking or emission.

For `checked/workspace`, compare the declared entries, resolved source edges, target kinds and identities, signatures, capabilities, and the expression tree around `work(next(seed)) + 1`.
For `checked/incompatible-argument`, compare the rejection phase, incompatible argument's source location and diagnostic family. This case has no checked graph to consume.
Compare rendered diagnostic text through the diagnostic snapshot flow.

### Guest invocation and ledger client

`interpret/` owns the reusable guest invocation. The input selects a checked contract and export and supplies an ordered list of typed values and hydrated resource handles. The embedding owns the backing snapshots.
On suspension, the guest exposes a pending request with its ID, target, evaluated arguments and result type. A reply matches that ID and carries a value or failure.
Guest completion reports `returned` with a result and resource changes by handle, or `trapped` with a trap kind. It preserves ordered instance observations separately from application events.

`starstream-ledger-krs/` owns ordered ledger references and the mapping from ledger input index to guest handle. The selected backend validates artifact and resource export identity when hydrating. A hydration failure rejects the input before guest invocation. On return, the client maps surviving handles to output lineage and assembles the transaction. Submission validates and publishes it separately.

For `transaction/continue-a` and `transaction/continue-b`, compare the ordered input references, returned outcome, logical output storage, callable capability set, previous-input index, and ordered application event identities and payloads. Compare handles by their binding to the input index and fresh allocations.
For `transaction/trap-after-update`, the first counter call completes and buffers `Updated(13)` before the second coordinator traps.
The trap stops transaction assembly, so the event remains a diagnostic observation of the attempt.
Both observers resolve the same two input references again and read their original counts `20` and `40` from the backing snapshots.
The native snapshot records that Wasmtime refuses the attempted storage read in the failed store. The KRS observer checks its diagnostic trace for a completed storage write before the trap. [Trap snapshot](snapshots/transaction-handoff/transaction/trap-after-update.json)
The hydration negative reuses the same ordered inputs with the first input's resource export replaced by a different export identity. Compare input rejection before root entry.

### Per-instance observations and replay

`interpret/` owns the semantic observations for entry and exit, imported call and result receipt, resource method dispatch, storage boundaries, and method registrations. Preserve process identity and order within each instance. Match calls to fresh callee instances, including repeated calls to the same export. Preserve handle scope and the full ordered registration sequence for replay. Application events from `emit` are collected separately.

`integration/` owns the adapter to [the existing interleaver](../../../../../starstream-interleaving-spec/src/interleaver.rs#L98). Its input is the root trace, loaded resource traces in loading order, then new instance traces in instantiation order, plus input method lists and any input token owner indices. Root-local input handles are explicit on the projected load. The interleaver produces process attribution, synthesized lifecycle steps and the transaction statement. Keep actual artifact-bound identities and committed values for replay tied to a published component.

The survivor trace comparison checks ordered event kinds by instance, coordinator and UTXO allocation, and scalar coordinator arguments and results.
The logical adapter encodes ordinary arguments separately from the four direct resource lanes.
The native replay comparison uses the captured statement, steps and process attribution.
The trace projection does not compare every storage word or registration payload between backends.
For a replay negative, the integration owner can remove the final `FinalizeCoordinator` from a captured survivor trace while retaining its statement, then exercise the [transaction replay verifier](../../../../../starstream-interleaving-spec/src/quint.rs#L172). This is a trace mutation applied to captured evidence.
The `native-replay` view re-interleaves the native capture, checks it against the captured statement and process attribution, exercises Quint on the unmodified trace, and repeats replay after removing the finalization step.

### Emitted artifact and ABI

`emit-wasm/` owns the per-contract artifact. Its interface includes the selected contract identity, core module, embedded `component-type` metadata, packaged component, decoded WIT and required linkage annotations.
For `checked/workspace`, compare the decoded imports and exports, resource ABI, and the link from the root's imported coordinator to the packaged callee digest. Keep byte-level preservation and digest checks specific to the artifact.
For a linking negative, the emitter owner can supply the root's existing link annotation with a different callee digest and exercise link resolution.
The wider emitter implementation is deferred.

## Interpreting native evidence

The existing native oracle supplies the graph, typecheck, and WIT views.
The transaction view uses the [native ledger observer](native-ledger-oracle/Cargo.toml), a standalone build of the native ledger client and proving runtime.
Its dependencies resolve separately from the Starstream language workspace.

The transaction observer reports three distinct results.

- `loaded_inputs` contains ordered references, the native snapshots used to seed the run, and their decoded `count` values.
- `guest` distinguishes return from trap. A return records the native input list, output lineage, decoded `count`, encoded native storage, capability words, and application events. Cross-backend comparisons should use logical storage and capabilities.
- `trace` contains the per-instance observations, the trace assembled by the native interleaver, and its statement when available. A trap or unavailable trace receives an explicit outcome. A successful call can still have an unavailable trace.

The native snapshots keep concrete observations of the provisional reference.
The paired projections compare ordered inputs and logical transaction effects, and compare call arguments, results, and trace ordering by instance on the successful cases.
The KRS replay adapter labels logical values for equality within its run. The native replay uses the actual artifact commitments.
The required peer checks compare the KRS and native observations directly. KINK also emits report-only comparisons against the typed fixture transport.
The locked handoff corpus stops before submission.
The [two-counter tests](#two-counter-transaction-through-submission) exercise submission separately.
Proof generation and verification remain outside both checks.

Build the transaction observer from the Starstream KRS workspace with `cargo build --locked --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml`.
The native client resolves the root's coordinator import against a map keyed by the actual emitted callee digest, so the successful transactions exercise the packaged link as well as the WIT snapshot.
The replay view requires the pinned Quint CLI from the [interleaving specification](../../../../../starstream-interleaving-spec/README.md).
The typed checked artifact carries unavailable source locations explicitly until KRS exposes typed parser source origins.

## Reproduce the composed comparison

From the Starstream KRS workspace, use the configured KRS executable and the pinned Quint CLI.

```sh
cargo build --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
cargo build --locked --manifest-path integration/kink/handoffs/native-ledger-oracle/Cargo.toml
export KRS
"$KRS" kink compare --corpus integration/kink/handoffs --locked --output text
bun test integration/kink/handoffs/interleave.test.ts integration/kink/handoffs/effect-events.test.ts
```

The locked run records seven agreeing native snapshots and six required peer checks.
The peer checks cover four transaction outcomes and two survivor trace projections.

## Two-counter transaction through submission

The standalone [counter tests](counter-handoff.test.ts) use the two survivor inputs from FLOW.toml and vary the source identically for both runtimes. One variation keeps both counters, one retires both and creates a new counter, and one requests the same signer twice. They exercise a simple constructor with an initial yield. Mixed fresh and continuing outputs, constructor callbacks and multiple fresh outputs are outside this adapter.
The hydration control corrupts the second point, checks that no guest body ran, then executes with the original snapshots on the same prepared inputs. This retries the input in a new guest execution.
They retain the assembled transaction, hydrated input bindings and complete instance history before KINK projection.
The tests compare the per-process events and scheduler outputs, run Quint, then carry KRS successors from loading through execution, output scanning and finalization.
A changed call receiver or argument must alter the observed history even when its event names are unchanged.

The capture supplies the artifact-specific script and constructor identities. The native host checks that setup returned snapshots for the compiled component. The adapter compares contract identity within each backend, method sets across backends and input references before replay.
For this Counter layout the adapter derives each storage root from the guest count and saved constructor argument using the native flat-value primitive. It assumes two present i64 fields and resume tag 2 at guest point 1. A control substitutes a different root with the same count and a different constructor argument. This checks the field association while sharing the commitment primitive. The guest artifact digest and native component digest use different encodings.
The native event encoder and fold derive process commitments, with coordinator numbering starting at one and UTXO numbering starting at zero.
The native verifier and KRS encoder share the fold primitive.
Swapping two UTXO process assignments must change the transaction commitment.
This tests the transcript and the bindings without generating a Wasm proof.

The ledger statement facet checks entry IDs derived from the guest handles against the public statement.
It must refuse the same transaction with swapped public IDs.
The submit facet receives the successfully bound transaction and host-supplied digest and nonce.
The tests read the published transaction, spend its survivor, then check both the historical snapshot and the empty live set.
With two survivors the first spend must preserve the other tip. With a fresh counter, declaring it as a continuation must fail binding. Two successful signer requests leave two replay steps and one required key. Removing that key fails statement binding. The current ledger refuses nonempty requirements with <code>input-unauthorized</code> and preserves the entire state.
The native ledger observer stops at assembly. Submission and subsequent reads here use the KRS ledger.

After building the observers above, run from the Starstream KRS workspace with the configured KRS and Quint executables.

```sh
(cd ../.. && cargo build -p starstream-interleaving-oracle)
bun test ../starstream-interleaving-krs/replay.test.ts ../starstream-interleaving-krs/finalize.test.ts
bun test ../starstream-ledger-krs/session.test.ts integration/kink/handoffs/counter-handoff.test.ts
```
