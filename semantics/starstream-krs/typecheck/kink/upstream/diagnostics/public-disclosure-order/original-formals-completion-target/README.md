# Original public formal storage policy

The base programs are the exact `require_hash_preimage.star` and `score.star` inputs to `starstream-to-wasm/snapshots::inputs` at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
The original native Typed AST records four explicitly public formals, all at parameter slot zero.

| Source owner | Formal | Storage destination |
| --- | --- | --- |
| `RequireHashPreimage::create` | `hash` | `_hash` |
| `ScoreProgress impl Score::plus_chips` | `chips2` | `chips` |
| `ScoreProgress impl Score::plus_mult` | `mult2` | `mult` |
| `ScoreProgress impl Score::mult_mult` | `mult_pct` | `mult` |

The frozen native checker accepts the two originals and all four disclosure recoveries. Each one-formal deletion removes exactly that written `pub ` prefix and produces one E0045 diagnostic owned by the same selected entry. Each recovery adds `disclose` around the corresponding private right-hand side. The remaining source bytes are identical to the original apart from these documented edits. [Sources and observed diagnostics](CASES.toml)

The comparison observes ordered module diagnostics and checked admission. The KRS observer verifies the empty execution graph on refusal. The four original bits come from the original native Typed AST snapshot. The pinned checker executable for the comparison exposes ordered diagnostics on the edited sources and supplies the acceptance or rejection reference. The original graph publication decision and effect of `pub` on callers have their own scope. [Existing formal policy cases](../formal-parameters/README.md)

Set `STARSTREAM_MODULE_CHECK_ORACLE` to the frozen module checker attested by the native completion census. Set `STARSTREAM_COMPLETION_SHA256LIB` to the pinned library used by the preimage fixture.
The Wasm file is staged at its original relative import path. Both peers verify its digest.

From `semantics/starstream-krs`, emit the diagnostic input definition and capture the scoped comparison.

```sh
leaf=typecheck/kink/upstream/diagnostics/public-disclosure-order/original-formals-completion-target
krs kink emit --package starstream-diagnostic-input --definition main --corpus "$leaf"
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 2
krs kink compare --package starstream-diagnostic-input --definition main --corpus "$leaf" --jobs 2 --locked
```
