# Guest invocation corpus

This corpus exercises the three transaction sources and arguments shared with the [architecture handoff](../../../integration/kink/handoffs/README.md).
It evaluates the checked graph with the interpreter's own setup script, then rehydrates its resource checkpoints into a fresh guest.
KINK compares guest completion or trap against a provisional native ledger capture.
The integration corpus compares composed transaction fields and interleaving observations.

From the Starstream KRS workspace, run `bun interpret/kink/handoffs/generate.ts` with `KRS` set to the configured tool.
Run `"$KRS" kink compare --corpus interpret/kink/handoffs --only native-starstream-guest-termination` with the [native handoff observer](../../../integration/kink/handoffs/README.md#interpreting-native-evidence) available.
