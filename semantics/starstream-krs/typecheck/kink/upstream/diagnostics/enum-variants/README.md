# Enum variant calls and match checking

Eight original compiler cases compare admission and diagnostic families for enum inference and matching. The constructor arity error reports E0030. Matching a variant from another enum reports E0025. A variant after a catch-all reports E0028. Structurally equal enums join to a common function result, and the same enums with different variant orders produce E0008.

Six controls cover direct tuple constructor calls, empty tuple payloads, and invalid arity, payload type, and use of parentheses for unit and record cases. Tuple arguments use the same checked argument rules as other calls. The interpreter consumes the existing checked variant representation.

The projection covers the static outcomes. Match expressions used as operands and nested payload patterns have separate obligations. [Enum diagnostic ordering](../enum-match-order/README.md) · [Open prelude values](../open-prelude-values/README.md)

```sh
bun progress.ts run typecheck typecheck/kink/upstream/diagnostics/enum-variants compare --locked --jobs 1
```
