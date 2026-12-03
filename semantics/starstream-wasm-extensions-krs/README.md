# `starstream-wasm-extensions-krs`

Starstream-specific [KRS](https://github.com/midnightntwrk/k-rust) (`k`) syntax and operational semantics extensions layered on top of [`wasm-krs`](../wasm-krs/).

Composed with `wasm-krs` via `[package.metadata.krs.definitions.main]` (`dependencies = ["wasm-krs:main"]`), emitting `STARSTREAM-WASM-SYNTAX` (importing `WASM-SYNTAX`) and `STARSTREAM-WASM` (importing `WASM`).

## Extensions

| Extension | Target in `wasm-krs` | Coverage |
| --- | --- | --- |
| Extern-name qualifiers | `wasm_krs::component::CompExternName`, `DecodeCompExternName` | `(implements "...")` (`wasm_component_model_implements(true)`), `(version-suffix "...")`, and `(external-id "...")`, including multi-qualifier chains |

## `kink` Test Corpus (`kink/`)

- `kink/definition.k` — composed K definition (`WASM-SYNTAX` + `WASM` + `STARSTREAM-WASM-SYNTAX` + `STARSTREAM-WASM`).
- `kink/ends.k` — wrapper exposing `wasmFinished`/`wasmRefused` `[[end]]` predicates over `STARSTREAM-WASM`.
- `kink/FLOW.toml` — `kink-flow` manifest covering:
  - `cases/01_extern_name_qualifiers.wat` — syntax corpus for `(implements ...)`, `(version-suffix ...)`, `(external-id ...)`, and chained qualifiers.
  - `cases/02_starstream_real_snapshot.wat` — real `starstream-to-wasm` snapshot (`effect_raise.star`) with `(@custom "component-type" ...)` and `(external-id ...)`.
  - `exec/01_component_implements.wast` — end-to-end execution test cross-checked against Wasmtime 51 (`--component-model-implements`).
  - `malformed/00_bad_extern_qualifier.wat` — parse-negative test for unknown extern-name qualifiers.

```bash
# Validate Rust compilation and KRS descriptor registration
cargo test -p starstream-wasm-extensions-krs

# Build the comparator binary
cargo build -p wasm-krs-compare

# Check and cross-compare against Wasmtime 51 (--component-model-implements)
kink-flow check semantics/starstream-wasm-extensions-krs/kink/FLOW.toml
kink-flow compare semantics/starstream-wasm-extensions-krs/kink/FLOW.toml --jobs auto --output text
```
