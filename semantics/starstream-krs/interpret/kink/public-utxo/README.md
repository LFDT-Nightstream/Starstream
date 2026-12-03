# Public UTXO methods in the original embedded tests

The corpus selects five original tests from `utxo_public.star`, the test from `score.star`, and the two-file `multifile/public_utxo` workspace test. The generator checks each original module graph once, then selects the test by declaring module and ordinal. The native observer runs the original files in Wasmtime and selects the test by its exported label.

The direct comparison checks normal termination and ordered application events. The output-context peer checks output count, dropped state, and the method registrations present at the active yield. Native captures the four 64-bit limbs for each method. The KRS observer hashes its actual method names with SHA-256 and compares the sorted digest lists, preserving multiplicity. The ordering of native registrations and the saved continuation state are separate observations.

The constructor checker uses the same body planner as ordinary bodies. The constructor carries the ABI scope permitted at `yield`, and methods permit `resume`. The interpreter gives each branch yield its own suspension point and searches either branch when restoring a snapshot. The original tests exercise a yield in a conditional tail and a suspended constructor whose later continuation emits an event. Lowering constructors with other structured continuations still has open cases.

A separate KRS probe restored both suspension points of `Counter::other` from the same checked graph. It recovered `advance` and `add` at point 4 and those methods plus `extra` at point 5. Point 6 was refused as an unknown suspension point.

All seven direct comparisons and all seven output-context peers passed the locked replay after the nested-expression parser change. Three locked KRS patterns check suspension points, storage, and method membership on the original inputs. All four authored mutants passed a fresh locked replay after the lowering refactor. The nested constructor catches reversed conditional branches. The explicit-ABI case catches skipped registration and a reused suspension point in yield lowering. The chained call catches missing public registrations.

Tier 1 records 414 covered obligations and 1,392 open obligations across the complete interpreter definition from these seven inputs. The coverage receipt uses definition SHA-256 `219ded1bf054ad791bd9914ca8e87eac6ca3d2091ffffa526f3d137d46f98080`.

From the Starstream KRS workspace with `KRS` configured, build the native oracle, generate the cases, and replay the locks.

```sh
cargo build --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle
bun interpret/kink/public-utxo/generate.ts
"$KRS" kink emit --corpus interpret/kink/public-utxo
bun progress.ts run interpret interpret/kink/public-utxo compare --locked
bun progress.ts run interpret interpret/kink/public-utxo query --locked --no-explain
bun progress.ts run interpret interpret/kink/public-utxo run --locked
bun progress.ts run interpret interpret/kink/public-utxo coverage --tier 1
```

The [named UTXO handoff](../../../typecheck/kink/name-resolution/named-utxo/README.md) also checks the imported constructor and method declaration identities against the checked graph.
