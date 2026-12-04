# Effect execution

KINK compares guest termination and the ordered scalar events emitted by the migrated and native fixtures.
The native observer runs the original embedded test with the same overflow mode.
The generator checks each original source as a module graph.
The interpreter runs the selected checked test by its module identity and zero-based test ordinal.
Ordinary scripts use the export request.
The [scope-exit fixture](../fixtures/effects/effect-scope-pop.star) wraps the script from the native proving runtime's scope-pop rejection case in an embedded test.

A raise searches scopes from the innermost scope outward.
The selected handler sees the scopes outside its own and starts with the arguments to the raise.
Its result resumes the raiser after restoring the visible scope chain.
An ordinary block exit or a function return removes each scope it crosses.
The compiler's WIT dispatcher can report that it found no handler for a frame.
Starstream handlers that complete in the covered source cases always resume the raiser.

The first comparison covers scalar effect arguments and returns, scope masking during a nested raise, early return, overflow, and an unhandled raise after scope exit.
Lexical capture, effectful resource continuations, foreign component handlers, and replay of effect events through the transaction interleaver remain open.

The native observer also runs six original embedded tests from `starstream-to-wasm/tests/inputs` on the pinned Starstream revision.

| Embedded test | Native and KRS observation |
| --- | --- |
| `effect_raise.star#Test` | Unit return and five `Log` values in order, `[1, 2, 3, 4, 5]` |
| `effect_raise_params.star#Test` | Unit return and `Log` values `[1, 65]`, including the value returned by the handler |
| `effect_raise_params.star#Unhandled` | `unhandled-effect` trap |
| `effect_outer_handler.star#Effect search reaches outer instance handler` | Unit return and `Log` value `[1]` from the caller's active handler during the UTXO method call |
| `events.star#Simple Emit` | Unit return and `Hello` values `[13, 17]` |
| `events.star#Call Main` | Unit return and `Hello` values `[1, 2]` across a function call |

Five more embedded tests check that passing a handle moves it. The native observer runs them on the current Starstream checkout, since the pinned revision predates moved handles.

| Embedded test | Native and KRS observation |
| --- | --- |
| `effect_handle_param.star#Handler takes the UTXO handle moved into an effect` | Unit return and `Log` value `[1]` from the handler's method call on the moved handle |
| `effect_handle_param.star#Using a UTXO handle after raising it traps` | Trap after `Log` value `[2]`, when the raiser probes the handle it moved into the effect |
| `utxo_upcast_move.star#Upcasting a UTXO twice traps` | Trap when the script passes the same handle a second time |
| `utxo_upcast_move.star#Passing a UTXO to a function twice traps` | Trap when the script passes the same `Utxo` local to a function a second time |
| `utxo_upcast_move.star#Reading a handle field of a moved struct traps` | Trap when the script reads the handle field of a struct local it passed to a function |

The pinned native `run_tests` snapshots for all four files also passed in one scoped test invocation. The KINK `effect-trap-kind` view checks the exact trap cause separately from guest termination. The scope-exit fixture and the original `Unhandled` test both exercise that view.

The four selected mutations cover outward search, the value returned to the raiser, removal of a completed handler scope, and classification of unhandled effects. The existing `handler-search` and `effect-after-scope-pop` inputs kill all four. The focused mutation run used five likely witnesses, and the saved mutation verdicts passed a locked replay. Tier 1 records 449 covered and 1,345 open obligations across the full interpreter definition from these 14 cases. These coverage and mutation receipts use definition SHA-256 `187e5a680da6693308e8d4c84d3bb427e3514b7d1c24f8bf86d04d48c50b8af0` and need refreshing after interpreter changes.

From the Starstream KRS workspace, build the native oracle with `cargo build --locked -p starstream-krs --features native-oracle --bin starstream-native-oracle`.
Generate the checked cases with `bun interpret/kink/effects/generate.ts` and the configured `KRS`.
Emit the current definition with `"$KRS" kink emit --corpus interpret/kink/effects`.
Compare with `bun progress.ts run interpret interpret/kink/effects compare --locked`.
Check the exact nested return, overflow trap, and unhandled effect with `bun progress.ts run interpret interpret/kink/effects query --locked`.
Check the saved mutation verdicts with `bun progress.ts run interpret interpret/kink/effects run --locked`.
