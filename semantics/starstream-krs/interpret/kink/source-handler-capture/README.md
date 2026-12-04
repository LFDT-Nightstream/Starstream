# Source-derived immutable handler captures

The source checker assigns each handler clause a lexical plan site.
An immutable local or formal argument crosses a handler boundary as that clause’s capture request for the resolved parent binding.
The existing constraint traversal records first uses and forwards ancestor requirements through each intervening clause.
References to the same binding share one slot, and handler parameters and locals retain their normal shadowing precedence.

Checked handler publication uses the enclosing body’s local numbering and the clause’s ordered capture requests.
A capture source names an enclosing local, argument, or inherited capture, with its resolved scalar type.
The slot in each `CaptureRead` is an argument ordinal after the effect parameters.
Opening a scope copies these values from its registering activation.
Dispatch uses the selected scope’s values even when another coordinator raises, and effect argument validation and observation see the declared arguments. [Checker layout](../../../typecheck/src/capture.rs) · [Guest scope](../../src/runtime/effect.rs)

Every guest case starts at the ordinary source graph checker and executes its generated artifact unchanged.
The original `handler-outer-read.star` bytes match the pinned code-generation failure fixture.
The native source checker accepts it at revision `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a` and its lowerer reports `unknown name value` at bytes 174–179.
KRS publishes the capture and emits `7`.
The `native-outer-read-lowering` snapshot observes that diagnostic independently. The adapter validates the original source digest and the same embedded-test selector as the guest case before invoking the pinned compiler. The guest query requires `Foo::Log(7)` and no remaining effect scopes. [Source-check comparison](../../../typecheck/kink/upstream/diagnostics/handler-capture/README.md)

| Guest witness | Checked layout and observation |
| --- | --- |
| Enclosing read | One `u32` local capture, one read at slot `0`, and event `7`. |
| Nested forwarding | The outer clause forwards `seed = 7`. The inner clause captures it once alongside `input = 11`. Reads use slots `0`, `1`, `0` and events are `25`, then `11`. |
| Cross-coordinator owner | `value + seed` captures the local before the formal argument in first-use order. The owner contributes `8` and `7` although the raising coordinator received `100` and `200`. The resumed owner emits `15`. |
| Tuple-pattern scalar | The handler captures the scalar local initialized from the tuple’s first element. `Fetch` returns `1`, as does the script. |
| Ordinary shadowing | The existing clause has no capture layout. Its own parameter supplies `11`, then the enclosing scope supplies `7`. |

The focused mutation view compares completion and ordered application events. Both controls independently change the first emitted value.

| Mutation | Witness | First emitted value |
| --- | --- | --- |
| Dispatch reads the raising activation | `generated/cross.toml` | 15 → 300 |
| Nested forwarding reads the parent handler’s first formal argument | `generated/nested.toml` | 25 → 33 |

The checker controls retain `unsupported/handler-capture` for an immutable aggregate capture and `rejected/immutable-assignment` for an attempted write to an immutable outer binding.
The [mutable place corpus](live-places/README.md) exercises scalar enclosing places during ordinary effect suspension.
Captured resources and storage and lifetime across UTXO suspension remain open.

Run from `semantics/starstream-krs` with `KRS` configured. The native adapter uses the [checked-integer observer](../overflow/u64-checked/native.rs) built at the pinned revision. Set `STARSTREAM_HANDLER_CODEGEN_ORACLE` to the equivalent executable if it is built outside the default native oracle target. The observer records compile diagnostics before any entry point is invoked.

```sh
leaf=interpret/kink/source-handler-capture
bun "$leaf/generate.ts" --exercise
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 1 --locked
"$KRS" kink query --corpus "$leaf" --full --no-explain --locked
"$KRS" kink run --corpus "$leaf" --full --compile-workers 1 --jobs 1 --locked
"$KRS" kink coverage --corpus "$leaf" --tier 1 --depth 1 --output json
```
