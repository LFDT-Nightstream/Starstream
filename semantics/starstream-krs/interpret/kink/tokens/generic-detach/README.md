# Generic token detach from the original diagnostic source

The native compiler accepts `generic-token-detach.star` during type checking and reports `no callable found for method 4294967293 on type Token` during Wasm generation.
The required snapshot repeats the diagnostic on the original bytes and records both the phase and rendered message. Native compilation stops before guest execution. [Source](../../../../typecheck/diagnostics-kink/cases/codegen/generic-token-detach.star) · [Native snapshot](snapshots/native-generic-detach-codegen/attached-owner.toml.json)

The interpreter uses the checked `run` entry from those same bytes.
The original `token_attach.star` module supplies the `Holder` and `MyToken` declarations and the real detach body.
The case loads holder 7 and token handle 12 with that owner and a stored count of 1 at the invocation boundary. [Companion source](../../../../../../starstream-to-wasm/tests/inputs/token_attach.star) · [Invocation](attached-owner.toml)

The query observes the original entry calling the declared callback for holder 7, the callback writing 0 and emitting `Detached(0)`, and the detach completing with token index 0 and a detached owner.
The required comparison and query share one case. [Flow](FLOW.toml) · [Runtime query](EXPECTATIONS.toml)

Run from `semantics/starstream-krs/` with the configured `KRS` and native oracle.

```sh
bun interpret/kink/tokens/generic-detach/generate.ts
"$KRS" kink emit --corpus interpret/kink/tokens/generic-detach
bun progress.ts run interpret interpret/kink/tokens/generic-detach compare --locked
bun progress.ts run interpret interpret/kink/tokens/generic-detach query --verify --locked
```
