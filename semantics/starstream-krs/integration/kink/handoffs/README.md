# Architecture handoff cases

[The handoff flow](FLOW.toml) uses the same sources for native module discovery, static checking, component interface inspection, and transaction construction.
The native oracles are provisional references.
Review their first captures before accepting snapshots.
A disagreement with the native ledger is evidence to investigate, especially while its runtime and tracing interfaces are evolving.

## Inputs

The [workspace](fixtures/) has two contract entries and a private helper module.
The root uses the helper inside an imported call inside an arithmetic expression.
The imported export executes twice in each successful run.
The [rejected source](rejected/root.star) passes a Boolean to the same imported export.
The enclosing expression and the incompatible argument exercise the static interface independently of execution.

For transaction cases, the input vector is the root's seed followed by the two setup values.
The native observer invokes the setup script separately for each value in fresh stores.
The two resulting snapshots become two genesis-indexed references for the fixture client.
The root receives the seed and those two references as arguments.
The three seeds select the source paths for A surviving, B surviving, and a trap in the second imported call.
The flow contains source and parameters. Reviewed native captures will supply the transaction and trace snapshots.

## Handoffs to approve

| Owner | Interface | Evidence from this fixture |
| --- | --- | --- |
| `syntax/` | Parsed programs and a dependency-ordered source graph with distinct declared contract entries | Native module discovery sees the root, the callee, and the helper |
| `typecheck/` and `typed-ast/` | Checked bodies, typed call expressions with resolved targets, import target kinds, and source origins | The checker observes the nested local and imported call, and reports the incompatible argument |
| `emit-wasm/` | Core module, packaged component interface, and import linkage for each selected contract | The native component interface shows the imported coordinator and resource ABI |
| `interpret/` | Selected export, evaluated arguments and hydrated handles in, with a return or trap, resource changes and ordered instance observations out | Native execution supplies the guest outcome and available native trace |
| `starstream-ledger-krs/` | Ordered input references, backend-specific hydration through the host, and transaction outputs whose lineage refers to input indices | The native client records the loaded inputs and constructed transaction fields |
| `integration/` | A projection from guest observations and loaded inputs into the existing interleaver | The observer returns separate per-instance histories, process attribution, transaction steps, and the statement when capture succeeds |

## Interpreting native evidence

The existing native oracle supplies the graph, typecheck, and WIT views.
The transaction view uses its opt-in `native-ledger-oracle` feature, which enables the native ledger client and proving runtime.
The feature is only required for this view.

The transaction observer reports three distinct results.

- `loaded_inputs` contains ordered references, the native snapshots used to seed the run, and their decoded `count` values.
- `guest` distinguishes return from trap. A return records the native input list, output lineage, decoded `count`, encoded native storage, capability words, and application events. Cross-backend comparisons should use logical storage and capabilities.
- `trace` contains the per-instance observations, the trace assembled by the native interleaver, and its statement when available. A trap or unavailable trace receives an explicit outcome. A successful call can still have an unavailable trace.

This is a snapshot flow for the native reference. It will gain direct KRS views as the producers implement the agreed handoffs.
The fixture does not submit a transaction, prove it, or verify its proof.
Run those comparisons through their existing ledger and interleaving boundaries when those claims are in scope.
