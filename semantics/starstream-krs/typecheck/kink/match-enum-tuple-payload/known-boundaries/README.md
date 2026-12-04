# Graph transport of deeply nested match arms

The source contains a match row for each of the 256 u8 values and a row for the other enum tag.
The frozen Starstream checker reports E0027.
Both the [checked-graph comparison](../graph-large/README.md) and [standalone checker claim](../standalone-large/README.md) use the same source bytes.

One inline graph JSON document reaches the pinned k-rust serde nesting limit before typed decoding.
The checked graph adapter writes bounded MatchArms tails as nested `$data-file` documents.
The loader retains the original source tree and module id, and the checker reports E0027 at that module.

From `semantics/starstream-krs`, set `KRS` to the pinned executable and run the existing graph adapter.

```sh
bun typecheck/run.ts --entry \
  typecheck/kink/match-enum-tuple-payload/known-boundaries/integer-all-byte-values.star
```
