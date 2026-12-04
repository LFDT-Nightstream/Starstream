# Original token attachment events

The original `starstream-to-wasm/snapshots::inputs` case `token_attach.star` selects native export `test19` by its external test label, “Attach a token to concrete utxos”.
The KRS peer executes the checked test at the same source label and ordinal.
It resolves each event declaration and compares its component ABI owner, event name and ordered U64 argument with the pinned native event stream.

Both peers verify the original source bytes at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The native peer reads the pinned snapshot and verifies its WIT export mapping.
The original native wrapper compared that snapshot with a live Wasmtime execution under `INSTA_UPDATE=no`.
Its receipt is `completion_target_snapshot_wrappers` in [native-baseline.toml](../../../../../docs/native-baseline.toml).
The flow pins the snapshot and wrapper receipt digests and parses the reported ABI owner, event name and scalar values.
It compares the event sequence through the ordinary guest and leaves the two ordered output resources in the [output-context peer](../embedded-output-context-completion-target/README.md).

From `semantics/starstream-krs`, emit the diagnostic input definition and replay the locked comparison.

```sh
leaf=interpret/kink/graph/exports/embedded-events-completion-target
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 1 --locked
```
