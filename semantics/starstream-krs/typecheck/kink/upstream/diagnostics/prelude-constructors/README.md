# Ground Option and Result constructors

Three original compiler inputs compare admission for an annotated `Option::Some`, an inferred `Option::Some`, and an annotated `Result::Ok`. Eight controls cover contextual `None` and `Err`, nested inference, type mismatch, incorrect argument counts, and member lookup.

Every constructor starts with fresh type variables for its payloads. An annotation or the supplied payload can fix those variables before the checker publishes the structural enum artifact. An inactive payload with no constraint retains a scoped type variable. [Open constructor corpus](../open-prelude-values/README.md)

```sh
bun progress.ts run typecheck typecheck/kink/upstream/diagnostics/prelude-constructors compare --locked --jobs 1
```
