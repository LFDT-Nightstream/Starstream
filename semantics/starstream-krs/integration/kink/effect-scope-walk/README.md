# Nested effect-scope traces

The corpus uses the source bytes passed to `trace_coordination_script` in the checkout's
[`effect_stack_walk.rs`](../../../../../starstream-proving-runtime/tests/effect_stack_walk.rs),
and compares them with the native runtime built from the same
[checkout](../../../native-revision.ts). `bun generate.ts` reconstructs the raw-string source and both constructor variants from that test.
The handler source is shared by the original runtime test and the ignored Quint test.

The native observer reads the effect-search steps from the interleaved execution and counts
the semantic instance traces and their skips. The KRS observer uses the checked module graph,
records checkpoints around outward search and handler entry, and counts distinct entered guest
instances. The entered effect identity uses the SHA-256 of the normalized ABI and effect names.
The comparison checks the ordered search steps, the instance count, and whether a search skip
adds an event to an instance trace.
The KRS observer checks that each search checkpoint is a prefix of the completed trace, each effect returns to its raiser, and the guest closes its invocations, continuation and effect scopes.

The standalone replay compares the exact two Quint fixture executions and effect owners at
the skip and handler milestones. The original Wasm constraint check, transaction circuit
satisfaction, and circuit rejection after removing the skip remain separate assertions. [Quint replay](quint/README.md)

From `semantics/starstream-krs`, with the native ledger observer built and `KRS` set,
generate the inputs and replay the lock. To use a separately built observer of the same
checkout, set `STARSTREAM_NATIVE_LEDGER_ORACLE` to its executable.

```sh
bun integration/kink/effect-scope-walk/generate.ts
bun progress.ts run integration integration/kink/effect-scope-walk compare --locked --jobs 2
```
