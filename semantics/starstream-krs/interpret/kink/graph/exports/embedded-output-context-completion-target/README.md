# Original embedded UTXO output contexts

The original `starstream-to-wasm/snapshots::inputs` wrapper prints an ordered native UTXO output context list for each returning embedded test.
This flow covers the eight successful originals whose output context lists were outside their earlier return and event comparisons.
Both peers verify the source bytes against the completion revision.
The native peer executes the original named component export and uses the same runtime test context as the original snapshot wrapper.
The checked guest selects the original test ordinal and verifies its source label and entry call.
For the anonymous recursion test, the native export is `test0` and its external test label is empty.

| Original embedded case | Native export | Compared output contexts |
| --- | --- | --- |
| `effect_outer_handler.star`, Effect search reaches outer instance handler | `test9` | One live UTXO with the `trigger` method digest |
| `token_attach.star`, Attach a token to concrete utxos | `test19` | Two live UTXOs in allocation order, each with an empty method set |
| `effect_early_return.star`, Test | `test0` | Empty |
| `effect_raise.star`, Test | `test2` | Empty |
| `effect_raise_params.star`, Test | `test5` | Empty |
| `effect_recursion.star`, anonymous | `test0` | Empty |
| `events.star`, Simple Emit | `test1` | Empty |
| `events.star`, Call Main | `test2` | Empty |

The guest projection follows the actual `Create` trace and reads the matching returned context for each handle.
It compares the ordered output list, the live status, and a multiset of four-word method digests within each context.
Native registration order, wrapper debug formatting, event values, and snapshots of continuation storage have separate observations.

From `semantics/starstream-krs`, link the observer against the pinned native artifacts and run the locked comparison.

```sh
leaf=interpret/kink/graph/exports/embedded-output-context-completion-target
bun "$leaf/link-native.ts" "$archive" "$cargo_artifacts" "$STARSTREAM_EMBEDDED_OUTPUTS_NATIVE"
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 2 --locked
```
