# Original WIT namespace checks

Eleven exact sources passed their original tests in the pinned native compiler.
The locked KINK peer compares acceptance and diagnostic families at the checked module graph.
The Cardano and Ledger catalog supplies both interfaces to the duplicate-alias case, so the checker reaches the alias collision.
Other cases cover the required `runtime` keyword, an absent member of a known namespace, type-name collisions, prelude shadowing, and unknown packages (E0035), interfaces (E0036), and members (E0037) in named imports.

The graph checker uses its declared WIT registry to reject unknown imports before consulting the supplied signatures.
A declared item with an unavailable signature has an unsupported WIT import outcome. An independent control imported `currentSlot as slot` under an empty catalog and under the full Cardano catalog. The graph was unsupported with the empty catalog and completed with the full catalog.
Full diagnostic rendering and callable signatures remain separate observations.

Run from `semantics/starstream-krs` with `KRS` and the native oracle available.

```sh
bun typecheck/kink/name-resolution/wit-packages/upstream/generate.ts --check
"$KRS" kink emit --corpus typecheck/kink/name-resolution/wit-packages/upstream
bun progress.ts run typecheck typecheck/kink/name-resolution/wit-packages/upstream compare --locked --jobs 1
```
