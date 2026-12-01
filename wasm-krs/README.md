# `wasm-krs`

A modular [KRS](https://github.com/midnightntwrk/k-rust) (`k`) syntax definition for **full concrete WebAssembly Text Format (WAT)** and the **WebAssembly Component Model**, scoped to the extensions used by Starstream and Nightstream.

This crate is currently **syntax-only** (it emits `WASM-SYNTAX` and `WASM` via `[package.metadata.krs]`, with a minimal `WasmSyntaxMachine` configuration and `#[k::end(finished)]` predicate in `src/lib.rs` so `kink-flow` can parse and test full WAT/Component documents without operational rewrite rules yet). All extension modules are compiled together unconditionally rather than behind feature flags.

## Reference Sources

The grammar and per-extension split are cross-checked against multiple authorities:

- **Nightstream Rocq & ISA:** `formal/wasm-rocq/Wasm2.v` (SpecTec-generated Wasm 2.0 in Rocq), `formal/wasm-rocq/Fragment.v`, and `crates/neo-wasm/src/isa.rs` (the 116 opcodes proved by the Nightstream zkVM).
- **Starstream compiler & runtime:** `starstream-to-wasm/` (core Wasm & component encoding, folded WAT snapshots, `(@custom ...)`, `(external-id ...)`) and `starstream-runtime/` (Wasmtime config including `wasm_component_model_implements(true)` and `THREADS = false`).
- **Bytecode Alliance `wasm-tools` (`wasmparser`, `wasmprinter`, `wast`):** canonical per-proposal instruction groupings (`_for_each_operator_group!`), feature registry (`WasmFeatures`), and exact WAT / Component WAT concrete syntax.
- **Official WebAssembly specifications:**
  - `WebAssembly/spec` (SpecTec `.spectec` grammar and text format rules),
  - `WasmCert/WasmCert-Rocq` (`theories/datatypes.v`),
  - `WebAssembly/component-model` (`design/mvp/Text.md` and `Binary.md`),
  - `runtimeverification/wasm-semantics` (KWasm) and `k-rust`'s `krs/semantics/kwasm` slice for KRS idioms.

## Scope

### Core WebAssembly (`src/core/`)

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
| `core/annotations.rs` | `custom-annotations` | `(@custom "name" ...)` annotations (including embedded `(component ...)` and byte-string payloads as emitted by `wit-component` / `starstream-to-wasm`) |

Proposals not currently needed by Starstream (`threads`, `simd`, `relaxed_simd`, `gc`, `exceptions`, `memory64`, `stack_switching`, `wide_arithmetic`) are omitted for now and can each be added later as a standalone module contributing to the existing open sorts.

### Component Model (`src/component/`)

| Module | Coverage |
| --- | --- |
| `component/mod.rs` | Shared open sorts (`Component`, `ComponentField`, `CompValType`, `CompType`, `CoreType`, `CompExternName`, `CanonOpt`, etc.) and syntactic lists |
| `component/types.rs` | Primitive value types (`bool`, `s8`..`u64`, `f32`, `f64`, `char`, `string`), compound types (`record`, `variant`, `list`, `tuple`, `flags`, `enum`, `option`, `result`), component `func` / `instance` / `component` types, and `core type` (core `func` and `module` types) |
| `component/resources.rs` | Resource types (`(sub resource)`, `(eq ...)`), handle types (`(own ...)`, `(borrow ...)`), and resource canonicals (`canon resource.new`, `canon resource.drop`, `canon resource.rep`) |
| `component/canonicals.rs` | `canon lift`, `canon lower`, and canonical options (`string-encoding=utf8\|utf16\|latin1+utf16`, `(memory ...)`, `(realloc ...)`, `(post-return ...)`) |
| `component/structure.rs` | `(component ...)`, `(core module ...)`, `(core instance ...)`, `(instance ...)`, `(func ...)`, `(core func ...)`, `(alias ...)`, `(import ...)`, `(export ...)`, `(start ...)`, inline abbreviations, and Starstream's `CompExternName` extensions: `(implements "...")`, `(external-id "...")`, and `(version-suffix "...")` |

## Key KRS Design Details

1. **Open-sort extensibility across files:** Shared sorts are declared in `k::sorts!` in `src/core/mod.rs` and `src/component/mod.rs`. Each Wasm extension lives in its own file and contributes a `#[k::constructors(sort = ..., result = KResult)]` enum to those open sorts (`PlainInstr`, `ValType`, `ModuleField`, `ComponentField`, etc.). Because KRS derives K symbols from `<lowerCamelEnum><Variant>`, per-extension enums never collide.
2. **Automatic folded WAT for every extension:** Concrete WAT allows both linear instruction sequences (`i32.const 1 i32.const 2 i32.add`) and folded S-expressions (`(i32.add (i32.const 1) (i32.const 2))`). Every extension adds its non-block instructions to `PlainInstr`, and `core/folded.rs` defines folded instructions generically over `PlainInstr` (`({instr} {args})`) plus folded `block`/`loop`/`if`. New extensions inherit folded syntax automatically.
3. **WAT lexical & K-scanner hygiene (`src/lexical.rs`):**
   - `k::layout!` defines whitespace, `;;...` line comments, and `(;...;)` block comments. Note that K's `#Layout` is regex-based, so block comments are matched non-nested (the same trade-off KWasm uses).
   - WAT identifiers start with `$` (`WasmId`), so they never collide with K's `#LowerId` or configuration cell names. Note that `:` is excluded from `IdChar` (matching KWasm's K-lexer trade-off) so K's `$PGM:WasmDocument` configuration variable is not swallowed as a single `WasmId` token.
   - Numeric literals (`NatLit`, `SignedIntLit`, `FloatLit`) support WAT decimal/hex forms with `_` separators, signs, and `inf`/`nan`/`nan:0x...`; `WasmString` covers quoted byte strings with escapes (`\t`, `\n`, `\r`, `\"`, `\'`, `\\`, `\xx`, `\u{...}`).
   - No `#[k::syntax]` template uses K's six reserved sentence keywords (`syntax`, `rule`, `claim`, `context`, `configuration`, `endmodule`) as a bare terminal, and no template is empty (KRS rejects empty templates).
4. **Clean `krs-unparse` round-tripping (`parse → unparse → parse`):** Space-separated WAT sequences use right-recursive non-empty constructors (`Elem: Elems` + `#[k::precedence(right (Cons))] #[k::syntax("{head} {tail}")] Cons`) with explicit empty variants or telescoping non-empty helper sorts (`FuncBody`/`FuncContent`/`FuncSpec`/`FuncInner`, `BlockBody`/`BlockTail`, `ParamsResults`, `CompFuncSig`, etc.) instead of `#[k::syntax_list(separator = "")]`. This avoids `krs-unparse`'s `Warning::EmptyList` (`.SortName` fallback on adjacent or non-terminal-delimited empty-separator lists) so every corpus document round-trips through `krs_exec::Semantics::unparse_program` with 0 warnings and an identical KORE AST.
5. **Component value vs. defined types (`src/component/mod.rs`):** `CompDefinedType` is a subsort of both `CompTypeDef` and `CompValType`, while `Index` is only a subsort of `CompValType`. This matches `wast` and keeps `(instance (type $idx))` / `(component (type $idx))` unambiguous (since `(type $idx)` is not a valid `InstanceTypeDecl` / `ComponentTypeDecl`).
6. **Precedence:** KRS requires an exhaustive `#[k::precedence(...)]` chain on any `#[k::constructors]` enum whose variant begins or ends with a field admitting the family's own sort (or a supersort); parenthesized / keyword-delimited WAT families need no chain and omit it, while non-empty right-recursive sequence enums declare `#[k::precedence(right (Cons))]`.

## `kink` Syntax Test Corpus (`kink/`)

The `kink/` directory holds a `kink-flow` test corpus exercising 100% of the authored syntax productions and lexical regex branches in `WASM-SYNTAX`:

- `kink/definition.k` — emitted K definition (`WASM-SYNTAX` + `WASM`) generated from `wasm-krs` descriptors.
- `kink/FLOW.toml` — `kink-flow` manifest declaring the `parse` (`accepts`) projection over `cases/*.wat` (25 positive documents covering Core MVP, folded WAT, all enabled Core extensions, custom annotations, binary/quoted modules & components, empty optional forms, Component Model types/resources/canonicals/structure, and a real `starstream-to-wasm` snapshot) and `malformed/*.wat` (10 parse-negative documents with `expect = { rejected = "parse" }`).
- `kink/MUTATIONS.toml` — generated grammar mutation sets:
  - `productions` (`delete-production`): deletes each of the 628 authored `WASM-SYNTAX` productions one by one; every kill (`mutant-rejects`) proves the positive corpus exercises that production.
  - `tokens` (`narrow-regex`): narrows each of the 72 lexical, token, and layout regex branches one by one; every kill proves every lexical branch (integer/float forms, string escapes, `IdChar`, comments, whitespace) is exercised.
- `kink/kink.lock` — locked killer verdicts for all 700 grammar mutations (700/700 killed) and all 10 parse-negative expectations.

To validate the corpus with `kink-flow` (built from `k-rust`):

```bash
# Admit definition.k and parse-check all positive and malformed cases
kink-flow check wasm-krs/kink/FLOW.toml

# Verify all 700 delete-production + narrow-regex grammar mutations against kink.lock
kink-flow run wasm-krs/kink/FLOW.toml wasm-krs/kink/MUTATIONS.toml \
  --lock wasm-krs/kink/kink.lock --locked --compile-workers 8 --jobs auto
```

`krs-collector` / `krs-compiler` dev-dependencies remain omitted from `wasm-krs/Cargo.toml` for now; `cargo test -p wasm-krs` validates all Rust code, KRS macro expansions, and host descriptor registration directly.
