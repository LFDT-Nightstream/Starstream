# Starstream source syntax

KRS reads the `#[k::syntax]` productions and precedence declarations to turn `.star` text into terms. For example, the addition production constructs `Add`, and multiplication precedence determines the children of `1 + 2 * 3`. [Expression grammar](src/lib.rs)
The `parse` facet takes the grammar's `SourceFile` term and uses `ProgramOf` to normalize its optional shebang and declaration list into a `SourceProgram` AST. The Bun loader runs the facet for each file and uses the ASTs to build a `SourceModuleGraph` with workspace-relative IDs, direct import edges, and contract entries. [Parse facet](src/parse.rs) · [Module loader](module-graph.ts)

## Corpus evidence

All single-file parser cases, malformed inputs, native divergences, pattern queries, and syntax mutations are consolidated into two canonical KINK manifests:

- [Canonical syntax corpus](kink/FLOW.toml) (`starstream-syntax:parse` · [patterns](kink/PATTERNS.toml) · [mutations](kink/MUTATIONS.toml) · [lock](kink/kink.lock)):
  - `cases/abis-effects/`, `cases/control/`, `cases/declarations/`, `cases/expressions/`, `cases/identifiers/`, `cases/imports/`, `cases/language/`, `cases/lexing/`, `cases/operators/`, `cases/resources/`, `cases/unicode/`, `cases/upstream/` — accepted Starstream programs compared against the native parser AST.
  - `cases/native-divergence/` — valid Starstream programs where KRS and the native parser still diverge due to remaining native parser defects or open syntax decisions (tracked as optional comparisons).
  - `malformed/` — parse-rejection fixtures compared against native parser rejection.
- [Isolated comment corpus](kink/isolated-comment/FLOW.toml) (`starstream-syntax:isolated-comment` · [patterns](kink/isolated-comment/PATTERNS.toml) · [lock](kink/isolated-comment/kink.lock)): LF-terminated comment ranges and prefixes using the same named comment regex as ordinary source layout.

The source AST comparisons cover syntactic structure; native source spans and comment metadata are separate evidence obligations.
