# Starstream Formal Semantics (`semantics/`)

This directory houses the executable [KRS](https://github.com/midnightntwrk/k-rust) (`k`) formal specifications and KINK verification corpora for Starstream.

## Crates

| Crate | Scope | Status / Entry |
| --- | --- | --- |
| [`starstream-krs/`](starstream-krs/) | Core Starstream compiler & guest execution semantics (`syntax`, `typed-ast`, `typecheck`, `interpret`, `emit-wasm`, `integration`) | [README](starstream-krs/README.md) · [Architecture](starstream-krs/docs/architecture.html) |
| [`starstream-ledger-krs/`](starstream-ledger-krs/) | Ledger genesis, funding, wire encoding, RPC interface, statements, submission, publication, read, and client rules (9 canonical corpora) | [README](starstream-ledger-krs/README.md) |
| [`starstream-interleaving-krs/`](starstream-interleaving-krs/) | Transaction scheduler, effect trace, loading, execution, finalization, token attachment/getters, UTXO output scan, and commitment rules (12 canonical corpora) | [README](starstream-interleaving-krs/README.md) |
| [`cardano-ledger-krs/`](cardano-ledger-krs/) | Cardano ledger integration corpus over `starstream-interpret:run` | [README](cardano-ledger-krs/README.md) |
| [`wasm-krs/`](wasm-krs/) | Core WebAssembly and Component Model concrete WAT syntax and operational semantics | [README](wasm-krs/README.md) |
| [`starstream-wasm-extensions-krs/`](starstream-wasm-extensions-krs/) | Starstream Component Model extern-name qualifiers layered over `wasm-krs` | [README](starstream-wasm-extensions-krs/README.md) |

## Generate definitions and verify recorded results

From the repository root, use a local k-rust checkout at the revision pinned in Cargo.toml.
Keep the pinned CLI’s default features enabled.
Its Z3 build must match the solver profile in the lockfiles.

```sh
bun semantics/starstream-krs/configure.ts /path/to/k-rust
export KRS=/path/to/k-rust/target/release/krs
bun semantics/starstream-krs/emit.ts
```

KRS writes a generated `definition.k` beside each `FLOW.toml`.
The emitter accepts one or more corpus directories to refresh just those definitions.
It leaves the tracked `kink.lock` files alone.
Run emission before locked checks in a fresh checkout and after changing a definition.
For example, to verify the isolated comment patterns from the repository root, run

```sh
corpus=semantics/starstream-krs/syntax/kink/isolated-comment
bun semantics/starstream-krs/emit.ts "$corpus"
CARGO_TARGET_DIR="$(pwd -P)/semantics/starstream-krs/target" "$KRS" kink query \
  --manifest-path semantics/starstream-krs/Cargo.toml --corpus "$corpus" --locked
```

The target directory lets generated collectors use the local KRS dependency configured above.
Keep the corpus inputs, patterns, mutations and verdicts under version control.
A locked command checks the recorded verdicts for its own section.
To inspect an emitted definition, open its local file after generation.

Run `bun semantics/starstream-krs/status.ts` to generate the local report in `semantics/starstream-krs/docs/progress.html`.
The report can read recorded results before emission, but needs the local definitions to estimate rule coverage.

The report’s comparison percentage counts required checks. Hover over it for optional differences, inconclusive results and skipped rows.
A mutation counts as killed when at least one observation distinguishes it. See `run.mutation` in the corpus lockfile for the result under each observation.
