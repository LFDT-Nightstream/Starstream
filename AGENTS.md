# AGENTS.md

## Where to Find Things

- **`README.md`** — Codebase structure and crate-by-crate overview; start here.
- **`docs/language-spec.md`** — The language spec; the interpreter implements it as the reference.
- **`docs/cli.md`** — Full CLI command reference (`check`, `docs`, `build`, `wasm`, `lsp`).
- **`docs/design.md`** — Background and motivation.
- **`impl-plan.md`** — Todo list and completed/finished feature info.
- **`website/README.md`** — Docs website and web sandbox build instructions.
- **`CONTRIBUTING.md`** — Contribution process.

## Commands

**Avoid running the full test suite** (`cargo test` at the workspace root). A few tests related to the proof system (under `interleaving/`) take forever in debug mode. Instead, scope tests to the crate(s) you actually changed: if you only touched `starstream-compiler`, run `cargo test -p starstream-compiler` and nothing more. Only CI runs the proof tests, in release mode.

**Before committing:** run `cargo fmt` and `cargo clippy` (CI enforces both `cargo fmt --check` and clippy), and commit with `-s` (DCO sign-off required).

## Semantics tooling

- Write scripts under `semantics/` in TypeScript and run them with Bun. Do not add Python scripts or invoke Python from those scripts.
- Use typed Wasm bindings for KRS and KORE operations exposed by those bindings.

## Non-Obvious Gotchas

- Wasm tests assert `source == formatted_source`, so test `.star` files must be pre-formatted.
- `Span` is chumsky's `SimpleSpan<usize, ModuleId>`, so it knows which file it points into. Use `span(start, end)` or `DUMMY_SPAN` rather than `Span::new()`, and `parse_module` when parsing a file in a module graph.
- Generated `tree-sitter-starstream/src/` output must be committed (CI checks `git diff --exit-code`).
