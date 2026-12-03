# Enum match diagnostic order

The original `typecheck::tests::non_exhaustive_match_error` and derived controls compare checked admission or the first diagnostic code.
The original source is checked against the upstream fixture manifest before either observer runs.
The native side reads the compiler's diagnostic code.
The KRS side maps its actual checked-graph refusal category to the same code.

The controls exercise duplicate variants, incompatible arm results, incompatible enclosing and explicit returns, and illegal ABI probes and repeated ABI method calls in or across arm boundaries.
The accepted width control checks that the literal 255 is represented as `U8` in the checked graph.
The overflow controls distinguish a deferred out-of-range literal from a missing enum variant.
The peer covers these code and admission observations.
Rendered source spans, payload-sensitive finite product patterns and mixed ordering for other intrinsic checks remain separate.

Run from `semantics/starstream-krs` with `KRS` and the native graph checker available.

```sh
"$KRS" kink emit --corpus typecheck/kink/upstream/diagnostics/enum-match-order
bun progress.ts run typecheck typecheck/kink/upstream/diagnostics/enum-match-order compare --locked --jobs 2
```
