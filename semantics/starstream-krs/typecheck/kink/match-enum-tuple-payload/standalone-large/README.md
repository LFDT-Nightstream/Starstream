# Standalone coverage of all u8 literals

This claim checks the standalone source entry against the exact 256-row u8 payload match.
The KRS final state rejects the source with `non-exhaustive-match`.
The frozen native checker at `583a8b2511f3ada84e9d10e2977b357e8bbc468a` reports E0027 for the same source digest.
The check uses the source file directly through the compiled grammar.
The [graph transport note](../known-boundaries/README.md) records the separate JSON nesting limit.

From `semantics/starstream-krs`, set `KRS` to the pinned compiler and `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker.

```sh
"$KRS" kink query --package starstream-typecheck --definition main \
  --corpus typecheck/kink/match-enum-tuple-payload/standalone-large --locked
bun typecheck/kink/match-enum-tuple-payload/standalone-large/verify-native.ts
```
