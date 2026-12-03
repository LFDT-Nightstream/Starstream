# Upstream event checking

The four fixtures preserve the original Rust typechecker inputs byte for byte. The native checker is built from the Starstream revision in the [migration manifest](../../../../docs/kink-upstream-migration.toml). The KRS observer parses each fixture and uses the ordinary checked module graph endpoint.

The `checked-event-outcome` projection compares these observations.

| Original selector under `typecheck::tests` | Observation |
| --- | --- |
| `abi_emit_traces` | Ordered event declarations and their parameter names and types. Each emission records the containing helper, the resolved event declaration, and the argument parameter slots and types in source order. |
| `emit_unknown_event_error` | Type checking rejects with the unknown-name category `E0001`. |
| `emit_arity_mismatch_error` | Type checking rejects with the argument-count category `E0030`. |
| `emit_type_mismatch_error` | Type checking rejects with the argument-type category `E0031`. |

The native adapter resolves each checked call's event-kind function identity to an ABI event declaration. The KRS adapter resolves its checked event identity within the entry module. The original native snapshots separately preserve rendered diagnostics and inference traces. [Native observer](native.rs) · [KRS observer](observe.ts) · [Original programs](../FLOW.toml)

From `semantics/starstream-krs`, with the pinned Cargo dependencies cached and `krs` on the path or set through `KRS`:

```sh
bun typecheck/kink/upstream/checked-events/build-native.ts
bun progress.ts run typecheck typecheck/kink/upstream/checked-events compare --locked --jobs 1
```

The companion controls compare call-keyword errors and event-name parameter shadowing against the same pinned compiler. [Call keywords](call-keywords/README.md)

## Open event-name pattern

| Input | Pinned native result | KRS result observed during triage |
| --- | --- | --- |
| `abi Events { event Transfer(x: i64); } fn main() { let Transfer = 1; emit Transfer(2); }` | `E0025` for interpreting the pattern as an enum reference | Accepted |
