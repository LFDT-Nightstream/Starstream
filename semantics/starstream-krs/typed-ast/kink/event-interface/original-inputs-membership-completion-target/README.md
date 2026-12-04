# Original single-file event import membership

This flow compares the complete event import set for all 38 emitted components in the frozen `starstream-to-wasm/snapshots::inputs` originals.
Eleven components import 12 events.
The remaining 27 components import no event interface, including the effect-only `effect_early_return.star`.
The two rejected originals produce no component for this comparison.

The checked peer reads resolved event declarations and uses the typed `event-interface` naming rule.
The native peer walks imports from the selected decoded world, verifies ownership by the `starstream:events` package, and compares ordered payload labels, scalar carriers, and the unit result.
For example, `events.star` imports `starstream:events/foo.hello(one: i32, two-two: i32)`.
`token_attach.star` imports both `attached(count: u64)` and `detached(count: u64)` from `starstream:events/my-token-events`.
The [original focused event comparison](../original-inputs-completion-target/README.md) lists the other positive signatures.

This projection observes event declaration publication at the component boundary.
Body execution, emitted event values, physical WIT order, and Core Wasm adapter encoding are separate observations.

From `semantics/starstream-krs`, reuse the [single-file decoder](../../component-exports/original-named-types-completion-target/README.md) and pinned SHA-256 Wasm library.

```sh
leaf=typed-ast/kink/event-interface/original-inputs-membership-completion-target
export STARSTREAM_AGGREGATE_TYPES_NATIVE=/absolute/path/to/pinned/observer-output
export STARSTREAM_COMPLETION_SHA256LIB=/absolute/path/to/frozen/sha256lib.wasm
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 3 --locked
```
