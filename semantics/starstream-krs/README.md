# Starstream KRS Semantics

Formal executable semantics for Starstream written in [k-rust (KRS)](https://github.com/midnightntwrk/k-rust) and verified with KINK.

## Architecture & Docs

- [Architecture map](docs/architecture.html) — stage pipeline, package boundaries, and native comparisons.
- [Live corpus status](docs/progress.html) — generated directly from the canonical `FLOW.toml`, `PATTERNS.toml`, `MUTATIONS.toml`, `definition.k`, and `kink.lock` files via `bun status.ts`.

## Canonical Packages & KINK Corpora

Each live runnable KRS definition owns **one canonical KINK corpus** following the [`wasm-krs`](../wasm-krs/kink/FLOW.toml) layout (`FLOW.toml`, `cases/`, `refused/`, `malformed/`, `PATTERNS.toml`, `MUTATIONS.toml`, `definition.k`, `kink.lock`):

| Stage / Crate | Canonical Corpus | KRS Definition |
| --- | --- | --- |
| `syntax/` | [`syntax/kink/FLOW.toml`](syntax/kink/FLOW.toml) (+ [`isolated-comment`](syntax/kink/isolated-comment/FLOW.toml)) | `starstream-syntax:parse`, `starstream-syntax:isolated-comment` |
| `typed-ast/` | [`typed-ast/kink/FLOW.toml`](typed-ast/kink/FLOW.toml) | `starstream-typed-ast:component-interface` |
| `typecheck/` | [`typecheck/kink/FLOW.toml`](typecheck/kink/FLOW.toml), [`typecheck/kink/graph/FLOW.toml`](typecheck/kink/graph/FLOW.toml) | `starstream-typecheck:main`, `starstream-typecheck:graph` |
| `interpret/` | [`interpret/kink/FLOW.toml`](interpret/kink/FLOW.toml) | `starstream-interpret:run` |
| `integration/` | [`integration/kink/handoffs/FLOW.toml`](integration/kink/handoffs/FLOW.toml) | `starstream-diagnostic-input:transaction` |
| `emit-wasm/` (scalar Core) | [`emit-wasm/kink/core/FLOW.toml`](emit-wasm/kink/core/FLOW.toml), [`emit-wasm/kink/script-abi/FLOW.toml`](emit-wasm/kink/script-abi/FLOW.toml) | `starstream-emit-wasm:core`, `starstream-emit-wasm:script-abi` |
| `../starstream-ledger-krs/` | `kink/{read,client,submit,wire,statement,rpc-interface,publication,funding,genesis}/FLOW.toml` | 9 ledger definitions |
| `../starstream-interleaving-krs/` | `kink/{effect-trace,token-attach,token-getter,token-loading,token-output-tail,transaction-commitment,transaction-execution,transaction-finalization,transaction-loading,transaction-scheduler,utxo-output-action,utxo-scan}/FLOW.toml` | 12 interleaving definitions |
| `../cardano-ledger-krs/` | [`../cardano-ledger-krs/kink/FLOW.toml`](../cardano-ledger-krs/kink/FLOW.toml) | `starstream-interpret:run` |
| `../wasm-krs/` | [`../wasm-krs/kink/FLOW.toml`](../wasm-krs/kink/FLOW.toml) | `wasm-krs:main` |
| `../starstream-wasm-extensions-krs/` | [`../starstream-wasm-extensions-krs/kink/FLOW.toml`](../starstream-wasm-extensions-krs/kink/FLOW.toml) | `starstream-wasm-extensions-krs:main` |

## Common Commands

See [generation and locked verification](../README.md#generate-definitions-and-verify-recorded-results) for the complete checkout setup. Generated `definition.k` files stay local.

Run from `semantics/starstream-krs`:

```sh
# Point local Cargo workspaces at a local k-rust checkout matching Cargo.toml's rev:
bun configure.ts /path/to/k-rust
export KRS=/path/to/k-rust/target/release/krs
bun emit.ts

# Build the self-contained native compiler/Wasmtime differential oracle:
cargo build -p starstream-krs --features native-oracle --bin starstream-native-oracle

# Generate docs/progress.html from recorded corpus results:
bun status.ts

# Run the standalone pipeline on a .star file:
bun syntax/run.ts ../../starstream-to-wasm/tests/inputs/add.star |
  bun typecheck/run.ts --ast |
  bun interpret/run.ts '[{"CallScript":{"name":"add","arguments":[7,5]}}]'

# Emit, check baselines, and compare a canonical KINK corpus:
"$KRS" kink emit --corpus syntax/kink
"$KRS" kink run --corpus syntax/kink --baselines-only
"$KRS" kink compare --corpus syntax/kink --locked --output text
```
