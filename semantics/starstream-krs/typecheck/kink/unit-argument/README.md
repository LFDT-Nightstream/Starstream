# Unit argument publication

A Unit parameter occupies an argument slot. A checked read publishes `ValueArgument` with that slot and type `Unit`, using the same artifact form as other aggregate argument reads. Before this rule, the checker could publish an unreduced `TypedArgumentValue(slot, Unit)` expression instead.

These fixtures include the exact unit identity that exposed the omission, the public-formal spelling, and a negative control returning the Unit argument from an `i64` function. The KRS observer checks the formal, result and complete checked expression on the successful paths. Both observers compare the acceptance and diagnostic family. The negative case expects native E0009.

The native module-graph checker pin is Starstream `87d5d7ad9a1d3a9396cee3d90c9d93a838a3cb0a`. This leaf starts with ordinary contiguous unit annotations. Lexical adjacency has a separate source parser boundary.

The [direct checker corpus](direct/FLOW.toml) feeds the same three files to the checker.
Both accepted forms exercise the Unit argument equation and publish slot zero. The wrong-result case rejects without a checked artifact.
Both positive cases distinguish the mutation that changes the slot to one.
An embedded guest smoke with the same helper calls `keep(())`, then emits `Marks(4)`. The pinned native guest and KRS both complete and emit that event.

```sh
krs kink emit --corpus typecheck/kink/unit-argument
krs kink compare --package starstream-diagnostic-input --definition main --corpus typecheck/kink/unit-argument --jobs 2 --locked
```
