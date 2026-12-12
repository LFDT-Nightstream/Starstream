# `starstream-wasm-extensions-krs`

Starstream-specific [KRS](https://github.com/midnightntwrk/k-rust) (`k`) syntax and operational semantics extensions layered on top of [`wasm-krs`](../wasm-krs/).

Composed with `wasm-krs` via `[package.metadata.krs.definitions.main]` (`dependencies = ["wasm-krs:main"]`), emitting `STARSTREAM-WASM-SYNTAX` (importing `WASM-SYNTAX`) and `STARSTREAM-WASM` (importing `WASM`).

## Extensions

| Extension | Target in `wasm-krs` | Coverage |
| --- | --- | --- |
| Extern-name qualifiers (grammar) | `wasm_krs::component::CompExternName` | Strict canonical order `"name" (implements "...")? (version-suffix "...")? (external-id "...")?` (each at most once; duplicates and out-of-order qualifiers rejected at parse time) |
| Extern-name primary resolution | `DecodeCompExternName` | Resolves qualified extern names to their primary `"name"` (matching Wasmtime 51: neither `implements` nor `external-id` aliases runtime lookup) |
| `implements` validation semantics | `WasmMachine` (`InstCompField`) | Enforces Wasmtime 51 `--component-model-implements` rules on component exports/imports, inline instance exports, and instance/component type declarations: instance-only items, plain kebab-name primary, valid interface-name target (`ns:pkg/iface[@ver]`) |

Validation descends into nested text component declarations even when the enclosing component never instantiates them.
Letters in each hyphen-delimited word of a kebab name must use the same ASCII case.
The interface version check covers the three numeric components, leading zero rules, prerelease identifiers and build metadata.
Major, minor and patch values must fit the pinned Wasmtime component validator’s unsigned 64-bit range.
Prerelease and build identifiers remain strings, including digit sequences larger than that range.
The comparison checks acceptance and results. It does not establish that the validators reject at the same stage.

## `kink` Test Corpus (`kink/`)

- `kink/definition.k` — composed K definition (`WASM-SYNTAX` + `WASM` + `STARSTREAM-WASM-SYNTAX` + `STARSTREAM-WASM`).
- `kink/FLOW.toml` — KRS-native `kink` manifest (`[spec] krs = { package = "starstream-wasm-extensions-krs", definition = "main" }`, `[coverage] parser_productions = true`):
  - `cases/*.wat` — syntax & Starstream-only corpus covering all 7 canonical qualifier combinations (including `(version-suffix ...)`, which requires `cm-canon-names` in Wasmtime 51) and real `starstream-to-wasm` snapshots.
  - `exec/*.wast` — end-to-end execution tests for `(implements ...)` and `(external-id ...)` (nested linking, `register`, type declarations, export ascription), cross-checked against Wasmtime 51 (`--component-model-implements`).
  - `refused/*.wast` — semantic refusal tests (non-instance `implements`, invalid primary names, non-interface targets, invoking by `external-id`), cross-checked against Wasmtime 51 (`--component-model-implements`).
  - `malformed/*.wat` — parse-negative tests (unknown qualifiers, duplicate qualifiers, missing string arguments, out-of-order qualifiers).
- `kink/MUTATIONS.toml` — authored semantic mutations targeting `STARSTREAM-WASM` decoding and validation rules.

```bash
# Validate Rust compilation, tests, and clippy
cargo test -p starstream-wasm-extensions-krs
cargo clippy -p starstream-wasm-extensions-krs -- -D warnings

# Build the comparator binary
cargo build -p wasm-krs-compare

# Check, compare against Wasmtime 51, verify coverage, and run mutations
# After the setup in semantics/README.md, use the configured collector directory.
bun semantics/starstream-krs/emit.ts semantics/starstream-wasm-extensions-krs/kink
export CARGO_TARGET_DIR="$PWD/semantics/starstream-krs/target"
"$KRS" check --package starstream-wasm-extensions-krs --definition main
"$KRS" kink check --package starstream-wasm-extensions-krs --definition main --corpus semantics/starstream-wasm-extensions-krs/kink
"$KRS" kink compare --package starstream-wasm-extensions-krs --definition main --corpus semantics/starstream-wasm-extensions-krs/kink --jobs auto --output text
"$KRS" kink coverage --package starstream-wasm-extensions-krs --definition main --corpus semantics/starstream-wasm-extensions-krs/kink --tier 1 --jobs auto --output text
"$KRS" kink run --package starstream-wasm-extensions-krs --definition main --corpus semantics/starstream-wasm-extensions-krs/kink --mutations semantics/starstream-wasm-extensions-krs/kink/MUTATIONS.toml --jobs auto --output verdicts
```
