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

## Live Status & Tooling

Generate the live corpus health dashboard (`semantics/starstream-krs/docs/progress.html`) and terminal summary across all canonical manifests:

```sh
bun semantics/starstream-krs/status.ts
```

To point all local semantics workspaces at a local `k-rust` checkout matching the pinned revision:

```sh
bun semantics/starstream-krs/configure.ts /path/to/k-rust
```
