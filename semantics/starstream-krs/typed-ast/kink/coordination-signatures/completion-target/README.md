# Completion-target coordination signatures

This comparison refreshes the eleven [coordination signature cases](../README.md) against Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
Each peer verifies the exact pinned bytes of the original fixtures and four controls before observing signatures.
The historical `9a13dc8` comparison keeps its existing sources, observer and lock.

The native peer compiles each fixture and reads the selected exports through `Contract::get_coordination_script`, `ScriptValueType` and `has_handles()`.
The KRS peer projects the same declared scripts from the checked module graph.
The comparison preserves parameter and result order, named record fields, builtin Option and Result identity, user variants, and recursively contained UTXO and token handle flags.
The handle kinds reflect the runtime classifier's categories. Across the eleven inputs, the peers observe 12 scripts, 19 parameters and five results. Nine parameters and one result contain handles.
The [completion receipt](completion-target.toml) binds the exact source bytes, observer sources, lock and equal native and KRS observations.

Four separate return controls pass the frozen native source checker and reach unsupported component result lowering for `Option` or user variants.
Both same-type controls reach the same lowering boundary as their cross-type neighbors.
The receipt records those native observations separately from the eleven signature peers. The earlier checked result-tag observations retain their [historical provenance](../IDENTITY-GAP.md).

From `semantics/starstream-krs`, use a prepared archive at the completion pin and its warmed native build target. The builder verifies the relevant archive source trees and links the existing observer to those Cargo artifacts. It records the binary and observer source SHA-256 values in the adjacent provenance file required by the peer.

```sh
leaf=typed-ast/kink/coordination-signatures/completion-target
export STARSTREAM_COMPLETION_SCRIPT_VALUE_ORACLE=/absolute/path/to/pinned-signature-oracle
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive "$STARSTREAM_COMPLETION_SCRIPT_VALUE_ORACLE"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
