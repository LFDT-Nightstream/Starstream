# `wasm-krs`

A modular [KRS](https://github.com/midnightntwrk/k-rust) (`k`) syntax and **operational execution semantics** definition for **WebAssembly Text Format (WAT)**, **WAST test scripts**, and the **WebAssembly Component Model + Canonical ABI**. Starstream-specific WebAssembly extensions (such as Component Model extern-name qualifiers `(implements ...)`, `(version-suffix ...)`, and `(external-id ...)`) live separately in [`starstream-wasm-extensions-krs`](../starstream-wasm-extensions-krs/).

The `main` facet defines WAT, WAST, Component Model, and execution with the `WasmMachine` configuration.
The `core-syntax` facet exposes the same Core Wasm and lexical terms for composition with another package, using the `wasm_mode=core_syntax` cfg.
KRS applies cfg values to a whole composition, so consumers select `wasm-krs:core-syntax` and declare that cfg alongside their own.

## Linking and execution scope

Executable scripts use strict linking by default. A script identifier such as `$a` selects a module for script actions.
Only `register` publishes an instance under an import string, even when the string is `"$a"`.
Before allocating a Core module the machine checks the external kind, the function signature, table element type, table and memory limits, and global mutability and runtime value kind.
A provider must meet the minimum at link time. A requested maximum requires a bounded provider with an equal or smaller maximum.
This model represents integer and reference globals. Float execution and complete component import subtyping remain outside this check.

The syntax fixtures under `cases/*.wat` explicitly opt into `ALLOW_STUBS`. They may instantiate without host implementations.
The execution comparisons exclude those fixtures. Unresolved imports in ordinary scripts fail at linking, even if no action calls the import.

## Reference Sources

The grammar, elaboration, and execution rules are cross-checked against multiple authorities:

- **Nightstream Rocq & ISA:** `formal/wasm-rocq/Wasm2.v` (SpecTec-generated Wasm 2.0 in Rocq), `formal/wasm-rocq/Fragment.v`, and `crates/neo-wasm/src/isa.rs` (the 116 opcodes proved by the Nightstream zkVM).
- **Starstream compiler & runtime:** `starstream-to-wasm/` (core Wasm & component encoding, folded WAT snapshots, `(@custom ...)`, `(external-id ...)`) and `starstream-runtime/` (Wasmtime config including `wasm_component_model_implements(true)` and `THREADS = false`).
- **Bytecode Alliance `wasm-tools` (`wasmparser`, `wasmprinter`, `wast`) & `wasm-component-ld`:** canonical per-proposal instruction groupings (`_for_each_operator_group!`), feature registry (`WasmFeatures`), and exact WAT / Component WAT concrete syntax.
- **Official WebAssembly specifications:**
  - `WebAssembly/spec` (SpecTec `.spectec` grammar, text format, and execution rules),
  - `WasmCert/WasmCert-Rocq` (`theories/datatypes.v`),
  - `WebAssembly/component-model` (`design/mvp/Text.md`, `Binary.md`, `Explainer.md`, `Linking.md`, and the official Python reference spec `design/mvp/canonical-abi/definitions.py`),
  - `runtimeverification/wasm-semantics` (KWasm) and `k-rust`'s `krs/semantics/kwasm` slice for KRS idioms.

Integer separators must occur between digits. The execution model checks decimal and hexadecimal i32/i64 bounds before wrapping, including nested code in uncalled functions, initializers and script arguments and expectations. The pinned Wasmtime toolchain can reject the same input during text conversion. Matching rejection does not establish identical phases.
Inline function type uses in bodies contribute to Core type numbering in source order, with the short block forms excluded. This is a check on instantiated modules, not a complete static validator.
The resource table reuses freed slots after drop and ownership transfer. Borrowed handles and outstanding lends have separate lifetime checks. The examples exercise reuse within an instance and do not establish general alias safety.

## Scope

### Concrete Syntax (`src/core/`, `src/component/`, `src/script.rs`)

#### Core WebAssembly (`src/core/`)

| Module | Wasm proposal / spec | Highlights |
| --- | --- | --- |
| `core/mod.rs` | Shared core open sorts | `ValType`, `NumType`, `RefType`, `BlockType`, `MemArg`, `PlainInstr`, `BlockInstr`, `FoldedInstr`, `Instr`, `ModuleField`, `Module`, syntactic lists |
| `core/folded.rs` | Concrete WAT folding | Generic folded S-expression wrapper over `PlainInstr`, plus folded `block` / `loop` / `if (then ...) (else ...)` and `Instr` unification |
| `core/mvp.rs` | Wasm 1.0 MVP + `mutable-global` | `i32`/`i64`/`f32`/`f64`, control, parametric, variable, memory (`load`/`store`, `memory.size`/`grow`), numeric ops, and full concrete module fields with `$id`, inline `(import ...)`, inline `(export ...)`, and inline type-use abbreviations |
| `core/multi_value.rs` | `multi-value` | Multi-parameter / multi-result block types and `(type idx) (param ...) (result ...)` type uses |
| `core/sign_extension.rs` | `sign-extension-ops` | `i32.extend8_s`, `i32.extend16_s`, `i64.extend8_s`, `i64.extend16_s`, `i64.extend32_s` |
| `core/saturating_f2i.rs` | `nontrapping-float-to-int-conversions` | `i32`/`i64.trunc_sat_f32`/`f64_{s,u}` |
| `core/reference_types.rs` | `reference-types` | `funcref`, `externref`, `ref.null`, `ref.is_null`, `ref.func`, `table.get`/`set`/`size`/`grow`/`fill`, typed `select (result ...)` |
| `core/bulk_memory.rs` | `bulk-memory-operations` | `memory.init`/`copy`/`fill`, `data.drop`, `table.init`/`copy`, `elem.drop`, passive/declarative `elem` & `data` segments |
| `core/tail_call.rs` | `tail-call` | `return_call`, `return_call_indirect` |
| `core/mvp.rs` + `semantics/core.rs` | `extended-const` | `i32`/`i64.{add,sub,mul}` + `global.get` in `global`, `data`, and `elem` constant expressions (folded & unfolded) |
| `core/annotations.rs` | `custom-annotations` | `(@custom "name" ...)` annotations (including embedded `(component ...)` and byte-string payloads as emitted by `wit-component` / `starstream-to-wasm`) |

Proposals not currently needed by Starstream (`threads`, `simd`, `relaxed_simd`, `gc`, `exceptions`, `memory64`, `stack_switching`, `wide_arithmetic`) are omitted for now and can each be added later as a standalone module contributing to the existing open sorts.

#### Component Model (`src/component/`)

| Module | Coverage |
| --- | --- |
| `component/mod.rs` | Shared open sorts (`Component`, `ComponentField`, `CompValType`, `CompType`, `CoreType`, `CompExternName`, `CanonOpt`, etc.) and syntactic lists |
| `component/types.rs` | Primitive value types (`bool`, `s8`..`u64`, `f32`, `f64`, `char`, `string`), compound types (`record`, `variant`, `list`, `tuple`, `flags`, `enum`, `option`, `result`), component `func` / `instance` / `component` types, and `core type` (core `func` and `module` types) |
| `component/resources.rs` | Resource types (`(resource (rep ...) (dtor ...))`, `(sub resource)`, `(eq ...)`), handle types (`(own ...)`, `(borrow ...)`), and resource canonicals (`canon resource.new`, `canon resource.drop`, `canon resource.rep`) |
| `component/canonicals.rs` | `canon lift`, `canon lower`, and canonical options (`string-encoding=utf8\|utf16\|latin1+utf16`, `(memory ...)`, `(realloc ...)`, `(post-return ...)`) |
| `component/structure.rs` | `(component ...)`, `(core module ...)`, `(core instance ...)`, `(instance ...)`, `(func ...)`, `(core func ...)`, `(alias ...)`, `(import ...)`, `(export ...)`, `(start ...)`, and inline abbreviations (`CompExternName` is kept as an open sort for downstream extension crates like `starstream-wasm-extensions-krs`) |

#### WAST Script Harness (`src/script.rs`)

Top-level `WasmDocument` accepts either a single `(module ...)` / `(component ...)` or a multi-command WAST execution script aligned with Bytecode Alliance's `wast` crate: `(register "name" [$id])`, `(invoke [$id] "export" <val>*)`, `(assert_return <action> <val>*)`, and `(assert_trap <action> ["msg"])`, with both core (`i32`/`i64`/`ref.null`/`ref.func`) and component (`bool`, `s8`..`u64`, `char`, `str`, `list`, `record`, `tuple`, `variant`, `enum`, `flags`, `option`, `result`) value literals.

### Operational Execution Semantics (`src/semantics/`)

Execution assumes valid modules/components (no static type-checking pass) and focuses on the Starstream execution fragment (integer/reference/memory Core Wasm without `f32`/`f64`, and synchronous MVP Component Model + UTF-8 + Resources without `utf16`/`latin1+utf16` or WASI 0.3 async `stream`/`future`).

| Module | Coverage |
| --- | --- |
| `semantics/mod.rs` | `WasmMachine` configuration (core store, component store, handle tables, resource metadata, named/active instances, `<results>`, `<status>`), `#[k::end(finished)]` / `#[k::end(refused)]`, shared runtime sorts, WAST script dispatch, and `TrapStop`-delimited trap unwinding |
| `semantics/tokens.rs` | WAT numeric/identifier/string token decoding via K `STRING.*` hooks (`token2string`, `replaceAll`, `string2base`), `_` separators, hex/signed integers, and full WAT string escapes (`\t`/`\n`/`\r`/`\"`/`\'`/`\\`/`\xx`/`\u{...}`) |
| `semantics/elaborate.rs` | Two-pass Core Wasm elaboration into normalized indexed IR: unfolds `FoldedInstr`, resolves `$id` binders across all 7 module index spaces + per-function params/locals + lexical labels, expands inline imports/exports/elem/data, and deduplicates implicit `TypeUse` function types |
| `semantics/core.rs` | Core Wasm instantiation (`InstCoreMod`, shared by top-level modules and Component Model `core instance`) and small-step execution: structured multi-value control (`block`/`loop`/`if`/`br`/`br_if`/`br_table`/`return`), `call`/`call_indirect`, tail calls (`return_call`/`return_call_indirect`), locals/globals, references & tables (`table.*`/`elem.drop`), linear & bulk memory (`load`/`store`/`memory.size`/`grow`/`fill`/`copy`/`init`/`data.drop`), all `i32`/`i64` arithmetic/bitwise/conversion/sign-extension ops; `f32`/`f64` instructions trap cleanly with `"floats not supported"` |
| `semantics/canon_abi.rs` | Direct port of `definitions.py` for synchronous MVP + UTF-8 + Resources: exact alignment/size/discriminant/flags layout math, flat type flattening & variant coercion (`MAX_FLAT_PARAMS = 16`, `MAX_FLAT_RESULTS = 1`), Unicode scalar & UTF-8 validation, linear memory load/store with `cabi_realloc`, flat lift/lower with indirect spilling, `post-return`, `may_enter`/`may_leave` reentrancy guards, `canon lift` / `canon lower`, and resource handle table semantics (`canon resource.{new,drop,rep}`, destructors, `own` ownership transfer, `borrow` lend-count tracking and leak trapping) |
| `semantics/component.rs` | Component Model instantiation, scoped core & component index spaces, nested components with outer lexical scope chains, `(core module)`, `(core instance (instantiate ...))` / inline exports, `(instance (instantiate ...))` / inline exports, `(alias core export \| export \| outer ...)`, type & resource resolution, `(import ...)` / `(export ...)`, `(start ...)`, and component-level `(invoke ...)` |

## Key KRS Design Details

1. **Open-sort extensibility across files:** Shared sorts are declared in `k::sorts!` in `src/core/mod.rs` and `src/component/mod.rs`. Each Wasm extension lives in its own file and contributes a `#[k::constructors(sort = ..., result = KResult)]` enum to those open sorts (`PlainInstr`, `ValType`, `ModuleField`, `ComponentField`, etc.). Internal runtime constructors use `#[k::constructors(..., internal)]` so they stay out of `WASM-SYNTAX`.
2. **Automatic folded WAT for every extension:** Concrete WAT allows both linear instruction sequences (`i32.const 1 i32.const 2 i32.add`) and folded S-expressions (`(i32.add (i32.const 1) (i32.const 2))`). Every extension adds its non-block instructions to `PlainInstr`, and `core/folded.rs` defines folded instructions generically over `PlainInstr` (`({instr} {args})`) plus folded `block`/`loop`/`if`.
3. **WAT lexical & K-scanner hygiene (`src/lexical.rs`):**
   - `k::layout!` defines whitespace, `;;...` line comments, and `(;...;)` block comments (non-nested, matching KWasm).
   - WAT identifiers start with `$` (`WasmId`), excluding `:` so K's `$PGM:WasmDocument` configuration variable is not swallowed as a single `WasmId` token.
   - `ScriptValSyntax::BoolConst` reuses K's builtin `Bool` token so `"true"`/`"false"` do not clash with `BOOL` in `WASM`.
4. **Clean `krs-unparse` round-tripping (`parse → unparse → parse`):** Space-separated WAT sequences use right-recursive non-empty constructors (`Elem: Elems` + `#[k::precedence(right (Cons))] #[k::syntax("{head} {tail}")] Cons`) with explicit empty variants or telescoping helper sorts instead of `#[k::syntax_list(separator = "")]`. Every syntax and execution corpus file round-trips through `krs_exec::Semantics::unparse_program` with 0 warnings and an identical KORE AST.

## `kink` Syntax & Execution Test Corpus (`kink/`)

- `kink/definition.k` — emitted K definition for syntax and execution.
- `compare/` (`wasm-krs-compare`) & `kink/comparators/` — persistent `--serve` (`kink-adapter-serve/1` / `kink-implementation/6`) comparator adapters for **Wasmtime 51** (Core Wasm + Component Model + Canonical ABI + Resources, required) and **WABT** (`wast2json` + `spectest-interp`, Core Wasm, optional/advisory).
- `kink/FLOW.toml` — KRS `kink` manifest (`[spec] krs = { package = "wasm-krs", definition = "main" }`, `[coverage] parser_productions = true`) using native `#[k::end(finished)]` / `#[k::end(refused)]` predicates and covering:
  - `cases/*.wat` — 25 positive syntax corpus documents (Core MVP, folded WAT, all enabled Core extensions, custom annotations, binary/quoted modules & components, empty optional forms, and Component Model types/resources/canonicals/structure/inline sugar; 728/728 `parser_productions`).
  - `exec/*.wast` — end-to-end execution test suites exercising Core `i32`/`i64` arithmetic/shifts/rotations/comparisons/sign-ext/traps, `extended-const`, structured multi-value control & tail calls, full-signature `call_indirect`, linear/bulk memory & tables (including overlapping copies, `externref`, and OOB traps), multi-module linking & `start`, Component Model flat + linear-memory lifting/lowering across all MVP types, cross-component indirect `canon lower` with separate memories/`cabi_realloc`, component instance `may_enter` poisoning on trap, per-call-frame resource borrow lends/destructors/borrow-leak/double-drop traps, `(alias outer ...)`/implicit outer lookups/core aliases/ascribed exports, inline sugar, and top-level component `(register ...)`.
  - `refused/*.wast` — negative runtime trap/error tests verifying `#[k::end(refused)]` (`crate::semantics::trapped`).
  - `malformed/*.wat` — parse-negative documents with `expect = { rejected = "parse" }` (including invalid `\u{...}` UTF-16 surrogates & `> 0x10FFFF`).
  - `upstream/{core,component}/*.wast` (`scope = "compare"`) — 46 filtered official Core Wasm 2.0 (33) and Wasmtime Component Model (13) `.wast` parity suites imported via `scripts/import-upstream-wast.ts`.
  - `accepts` and `results` projections with required `wasmtime` and advisory `wabt` `[[implementation]]` legs and `[[check]]`s.
- `kink/MUTATIONS.toml` — authored mutations for linking, resource reuse, numeric bounds and execution.
- `kink/PATTERNS.toml` — structural end-state and result invariants.
- `kink/kink.lock` records run, coverage, comparison and query verdicts separately. Each command updates its own section.

The optional WABT adapter searches the system PATH followed by `target/wabt/bin` at the repository root.
Place both `wast2json` and `spectest-interp` there for a checkout-local installation.
WABT checks Core script assertions. The adapter reconstructs results from passing assertions and cannot report the return values of bare invocations.
Component Model scripts are outside its domain.

To validate with `cargo` and `krs kink`:

```bash
# Validate Rust compilation, KRS macro expansion, and descriptor registration
cargo test -p wasm-krs

# Build and test the Wasmtime / WABT comparator binary
cargo test -p wasm-krs-compare && cargo build -p wasm-krs-compare

# Check definition, corpus, mutations, and patterns
# After the setup in semantics/README.md, use the configured collector directory.
bun semantics/starstream-krs/emit.ts semantics/wasm-krs/kink
export CARGO_TARGET_DIR="$(pwd -P)/semantics/starstream-krs/target"
"$KRS" kink check --package wasm-krs --definition main --corpus semantics/wasm-krs/kink

# Exercise the table32 size limit only in the sparse KRS model.
"$KRS" cases --manifest-path semantics/wasm-krs/Cargo.toml --package wasm-krs --definition main semantics/wasm-krs/scripts/table-growth.toml

# Verify all locked sections (compare, mutations, queries, Tier-2 coverage)
"$KRS" kink compare --package wasm-krs --definition main --corpus semantics/wasm-krs/kink --jobs auto --locked --output text
"$KRS" kink run --package wasm-krs --definition main --corpus semantics/wasm-krs/kink --jobs auto --locked --output verdicts
"$KRS" kink query --package wasm-krs --definition main --corpus semantics/wasm-krs/kink --locked
"$KRS" kink coverage --package wasm-krs --definition main --corpus semantics/wasm-krs/kink --jobs auto --locked --output summary-json
```

`krs-collector` / `krs-compiler` dev-dependencies remain omitted from `semantics/wasm-krs/Cargo.toml` so workspace builds stay lightweight and independent of `k-rust` compiler crates.
