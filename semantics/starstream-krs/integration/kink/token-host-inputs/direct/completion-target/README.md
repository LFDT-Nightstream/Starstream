# Completion-target direct token host setup

This leaf refreshes the original `token_attach::move_token` and `token_attach::attach_minted_token` assertions at `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
Both peers verify the exact `token_attach.star` fixture and reuse the direct holder and mint setup from the parent corpus.
The comparison observes normal completion and ordered application events. The observers verify the event ABI and `u64` payloads.

The native adapter checks both runtime stacks are empty after the call.
The KRS adapter independently checks its continuation, invocation and effect state, the token behind the callback events, and its final logical attachment owner.
The original setups each use one contract instance. The comparison covers their observed token callbacks and leaves cross-component dispatch outside these cases.

From `semantics/starstream-krs`, use a prepared archive at the completion pin. The builder verifies the relevant archive source trees, reuses warmed runtime dependencies and resolves `hex` from the pinned Cargo lock. It writes an adjacent provenance file binding the executable and observer sources to the target.

```sh
leaf=integration/kink/token-host-inputs/direct/completion-target
export STARSTREAM_COMPLETION_TOKEN_INPUT_ORACLE=/absolute/path/to/target-token-input-oracle
bun "$leaf/build-native.ts" /absolute/path/to/pinned/archive "$STARSTREAM_COMPLETION_TOKEN_INPUT_ORACLE"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
