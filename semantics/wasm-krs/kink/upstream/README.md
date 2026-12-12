# Upstream `.wast` Parity Suites

This directory holds filtered official Core Wasm 2.0 (`WebAssembly/spec/test/core`,
33 suites in `core/`) and Component Model
(`wasmtime/tests/misc_testsuite/component-model`, 13 suites in `component/`)
`.wast` test suites wired into `semantics/wasm-krs/kink/FLOW.toml` as
`scope = "compare"` program groups (so they are cross-checked against Wasmtime 51
in `krs kink compare` without adding overhead to `run`, `coverage`, or `query`).

## Usage

Import and filter a local checkout into this directory (with Wasmtime 51 verification):

```sh
bun semantics/wasm-krs/scripts/import-upstream-wast.ts /path/to/spec/test/core \
  --prefix core_ --verify-wasmtime

bun semantics/wasm-krs/scripts/import-upstream-wast.ts /path/to/wasmtime/tests/misc_testsuite/component-model \
  --prefix comp_ --verify-wasmtime
```

Run differential triage across staged files (Wasmtime 51 `--serve` vs `krs`):

```sh
bun semantics/wasm-krs/scripts/triage-upstream.ts
```
