# Immediately delimited bare-read locations

This comparison uses the original single-file Wasm fixture bytes at Starstream `583a8b2511f3ada84e9d10e2977b357e8bbc468a`.
It compares 43 bare-read wrappers across 11 fixtures, including names in token callbacks.
Each observer selects identifier occurrences followed immediately by `.`, `)`, `;`, or `,`.
It compares the owning body, spelling, identifier range, and expression range.
Native reads the `Expr::ScopedName` wrapper range and KRS reads the term range of its name token.

All 44 other bare reads have an equal identifier start and a native wrapper end that includes trailing layout.
Their exact ranges and source fixture identities remain in [the audit](AUDIT.toml).
The existing [atomic](../completion-target/README.md) and [token](../token-bodies/README.md) comparisons cover their identifier ranges.
The native-compatible padded envelopes require the [scanner layout interface](../../../../../docs/krs-typed-source-origins.md).

The twelfth fixture, `option_result.star`, verifies the original `Option::None` qualified read independently on each side.
It asserts native `[92, 105)` with its LF and KRS `[92, 104)`, then compares the reported identifier components.
The [qualified range audit](../qualified/ENVELOPES.toml) records that difference.
Method-head and yield wrappers remain in the [compound audit](../compound/AUDIT.toml).

Use the native expression observer and located KRS parser and IR from the [qualified expression comparison](../qualified/README.md).
The original hash-preimage import uses the pinned `sha256lib.wasm`.

```sh
leaf=syntax/kink/wasm-upstream/expression-locations/read-wrappers
"$KRS" kink emit --corpus "$leaf"
"$KRS" kink compare --corpus "$leaf" --jobs 2 --locked
```
