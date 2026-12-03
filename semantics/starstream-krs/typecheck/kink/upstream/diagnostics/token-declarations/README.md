# Original token declaration checks

This corpus compares nine original native compiler tests at the checker boundary. Two programs check admission of a token and its attach and detach calls. Seven cases compare the diagnostic families for invalid callback parameters, mint result annotations, unknown methods, missing mint and implementation declarations, duplicate implementations, and use of the reserved `Token` ABI name.

The comparison checks admission and diagnostic families. Native snapshots still record labels and rendered messages. Guest execution has its own token corpus.

```sh
bun progress.ts run typecheck typecheck/kink/upstream/diagnostics/token-declarations compare --locked --jobs 1
```
