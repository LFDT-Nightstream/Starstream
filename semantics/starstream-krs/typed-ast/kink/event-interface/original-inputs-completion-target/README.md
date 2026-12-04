# Original single-file event imports

This leaf compares original source fixtures from `starstream-to-wasm/tests/snapshots.rs::inputs` at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
Both observers verify every source against that revision.

| Original input | Interface suffix | Event signatures |
| --- | --- | --- |
| `effect_outer_handler.star`, `effect_recursion.star` | `effects` | `log(point: u32)` |
| `effect_raise.star`, `effect_raise_params.star` | `foo` | `log(point: u32)` |
| `events.star` | `foo` | `hello(one: i32, two-two: i32)` |
| `score.star` | `score` | `finish(total: u64)` |
| `token_attach.star` | `my-token-events` | `attached(count: u64)`, `detached(count: u64)` |
| `token_mint_burn.star` | `my-token-events` | `test(total: u64)` |
| `utxo_fn.star`, `utxo_main_fn.star` | `foo-abi` | `hello-event()` |
| `utxo_public.star` | `observations` | `value(value: i64)` |
| `effect_early_return.star` | None | No event imports |

The projection compares full `starstream:events/...` interface names, function names, ordered parameter labels and scalar types, and the unit result.
KRS selects the module’s checked event declarations and uses the typed EventInterface naming rule for ABI and event names.
For these original lowercase ASCII parameter labels, underscores become hyphens.
Native reads the actual Wasmtime component import instances and their function types.

At the pinned compiler revision, event imports are prepared from the checked ABI declarations before routine bodies are compiled.
The projection compares declarations with imports independently of source emission sites and runtime execution.
The empty original has an effect declaration and no event declaration.
Physical WIT, core imports, component section ordering and Wasm emission are outside the projection.

From `semantics/starstream-krs`, build an observer from a prepared pinned archive with cached native dependencies.
The comparison requires the pinned observer and its attestation.

```sh
leaf=typed-ast/kink/event-interface/original-inputs-completion-target
export STARSTREAM_SINGLE_FILE_EVENT_NATIVE=/absolute/path/to/oracle-output
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive "$STARSTREAM_SINGLE_FILE_EVENT_NATIVE"
"$KRS" kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
