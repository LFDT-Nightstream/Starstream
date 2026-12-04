# Mutable scalar handler places

The checker publishes the resolved lexical slot for a captured local and forwards its identity through nested handler clauses.
Each typed assignment names the hidden capture slot independently of the clause's explicit effect parameters.
The guest gives a captured place one identity while its owning scope is open. Reads by the protected subject and its handler use the current value, and assignment updates that same place.
The owning scope restores the updated local after a normal exit and releases its live places on completion, return, or trap.

| Source | Guest observation |
| --- | --- |
| `read-after-subject-mutation.star` | The protected subject changes the local before raising. The handler and enclosing continuation both observe 2. |
| `assignment-unknown-name.star` | The enclosing script returns 3 after the handler writes 3. |
| `nested-captures.star` | The inner handler writes the outer handler's argument into the original enclosing place. The script returns 7. |
| `capture-public-read-warning.star` | The public capture retains its typed disclosure warning and the enclosing script returns 3. |
| `local-shadow.star` | The handler-local assignment keeps its own binding. The events are 9 then 2. |
| `capture-cleanup.star` | Two repeated updates survive an early return as 2. A separate handled raise traps after writing. Both paths release their places. |

The original immutable assignment still reports `immutable-assignment` during generation.
The [source-checking peer](../../../../typecheck/kink/upstream/diagnostics/handler-capture/README.md) independently compares checker acceptance and diagnostics at the pinned revision.
Its native source acceptance does not establish native execution. Pinned native lowering cannot read or assign these enclosing locals. [Pinned lowering observations](../nested-formal/README.md)
Persistence across UTXO yield, captured aggregate and resource places, and general native callbacks are outside these cases.

From `semantics/starstream-krs`, with the standard `KRS` executable configured:

```sh
leaf=interpret/kink/source-handler-capture/live-places
bun "$leaf/generate.ts"
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink query --corpus "$leaf" --full --no-explain --locked
"$KRS" kink run --corpus "$leaf" --compile-workers 1 --jobs 1 --locked
```
