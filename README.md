# Starstream

<img align="right" src="docs/starstream.svg" width="15%">

![GitHub License](https://img.shields.io/github/license/LFDT-Nightstream/Starstream)
[![OpenSSF Best Practices](https://www.bestpractices.dev/projects/11406/badge)](https://www.bestpractices.dev/projects/11406)
[![OpenSSF Scorecard](https://api.scorecard.dev/projects/github.com/:user/:repo/badge)](https://scorecard.dev/viewer/?uri=github.com/:user/:repo)

<!-- Keep this section in sync with `website/docs/index.md`. -->

Starstream is a language that uses coroutines as its core primitive that is optimised to run in a zkVM (such as [Nightstream](https://github.com/LFDT-Nightstream/Nightstream)).
The end goal is a language and VM that can be used across any blockchain that chooses to include it.

Unique features of Starstream:

- Native folding scheme support for both on variable updates & function application (only VM that provides both)
- UTXO-based (only zkVM-optimized language development with this property)
- Coroutines as its core primitive (only blockchain VM that does this)

Learn more:
- Basic overview: [video](https://www.youtube.com/watch?v=zzk-hVfNW1A) and [slides](https://docs.google.com/presentation/d/1_o9lHQJqFQtUOJovLLBF7E--C73ikaRDpPurZPt1-q8/edit).
- Technical overview: [video](https://www.youtube.com/watch?v=qjoSF7EV0BQ) and [slides](https://docs.google.com/presentation/d/127mS6K3XBkWJOmctxfDi2HrSQl3Zbr3JBBwWay9xHGo/edit).

Starstream working group on Discord: https://discord.gg/9eZaheySZE.

## References

- [Language spec]
- [Design document](docs/design.md) - Background and motivation
- [Implementation plan](impl-plan.md) - Todo list and completed/finished feature info

## Getting started

<!-- TODO: Link to the web sandbox, CLI releases, published VSC and Zed extensions. -->

Read more about how to use Starstream on the documentation website: https://lfdt-nightstream.github.io/Starstream/#getting-started

To begin working on Starstream from this repository:

- Use `./starstream` to build and run the command-line interface and show its help message with more information.
- Before invoking Cargo directly, run `./scripts/fetch-nightstream` to fetch the official Nightstream revision from `nightstream.rev`. The CLI launcher does this automatically.
- Use `cargo test` to run the [tests](#tests).
- See [`website/`] for how to build it and its organization.
- See [`vscode-starstream/`] for build instructions. Use VSCode's "Launch extension" mode to debug.
- Use Zed to build and install `zed-starstream/` as a development extension.

### Compile a file

```bash
./starstream wasm -c $your_source.star -o $your_module.wasm
# Can view disassembly using:
wasm-dis $your_module.wasm  # from binaryen/emscripten
wasm2wat $your_module.wasm  # from wabt
```

For multi-contract projects, use `./starstream build` instead — see the
[CLI docs](./docs/cli.md) for the full command set (`check`, `docs`,
`build`, `lsp`).

[language spec]: ./docs/language-spec.md

## Codebase structure

The Starstream DSL implementation and documentation website live in this repository.

Starstream is being built bit-by-bit, starting with full tooling for a simple
language and adding each feature across the whole stack.

Concerns are separated into several crates. The 'compiler' turns source code
into a validated AST, which is then interpreted directly or compiled further
to a target such as WebAssembly.

Compiler:

- `starstream-types/` - Common AST types.
  - Used as the interface between parsing and code generation.
- `starstream-compiler/` - Starstream language implementation.
  - `parser/` - Parser from Starstream source code to AST.
  - `formatter.rs` - Opinionated auto-formatter.
  - TODO: type checker.
- `starstream-interpreter/` - AST-walking reference interpreter.
- [semantics/starstream-krs/](semantics/starstream-krs/) - Executable KRS semantics and KINK corpus for Boolean scripts and UTXO suspension and resumption.
  - Implements the [language spec] in an easy-to-audit way.
  - Not optimized, but used as a comparison point for other targets.
- `starstream-to-wasm/` - Compiler from Starstream source to WebAssembly modules.
- `starstream-wasm-opt/` - Wasm-to-Wasm optimization of compiler output,
  aimed at executing fewer instructions in the prover.

Tooling:

- `tree-sitter-starstream/` - [Tree-sitter] definitions including [grammar] for syntax highlighting and analysis.
- `starstream-language-server/` - [LSP] server implementation.
- `starstream-language-server-web/` - Compiles the language server to WebAssembly ([Web Worker] only, uses [wasm-bindgen]).
- `starstream-sandbox-web/` - Compiles `starstream-to-wasm/` to Wasm for use in the web sandbox (freestanding).
- `starstream-compiler-web/` - Compiles the compiler to Wasm (freestanding) for
    `WasmCompiler` in `starstream-js/`: `cargo build -p starstream-compiler-web
    --release --target wasm32-unknown-unknown`.

[Web Worker]: https://developer.mozilla.org/en-US/docs/Web/API/Web_Workers_API
[wasm-bindgen]: https://wasm-bindgen.github.io/wasm-bindgen/reference/deployment.html

Executor and VM:

The guest execution is based on wasmtime, and the proving side is implemented
in [Nightstream](https://github.com/LFDT-Nightstream/Nightstream) under the
`neo-wasm` crate, alongside the underlying folding/IVC scheme. This includes
both core wasm instrumentation/tracing generation and the CCS/relation that
gets folded.

The host/embedder side of the WASM execution is split between

- `starstream-runtime/` - Component ABI bindings, contract linking, and UTXO
instance management
- `starstream-runtime-web/` - Runs `starstream-runtime/` on wasm32 in a JS host:
    Wasmtime's custom fiber and virtual memory C ABIs, with fibers and an
    executor on JSPI.
- `starstream-ledger/` - Ledger-backed execution: resolves transaction inputs,
    loads UTXO state, runs coordination scripts, and collects transaction
    outputs.
- `starstream-ledger-web/` - Compiles the ledger and its client to Wasm
    (freestanding) for `WasmLedger` and `WasmClient` in `starstream-js/`:
    `cargo build -p starstream-ledger-web --release --target
    wasm32-unknown-unknown`.

With the Starstream specific proving side in:

- `starstream-interleaving-prover/` - Defines the circuit/relation that
constrains all the Starstream host interactions the guest can/must do. The
folding scheme and related apis are in
[Nightstream](https://github.com/LFDT-Nightstream/Nightstream).
- `starstream-proving-runtime/` - Defines host event (starstream effects)
bindings for wasm proofs, which encode which functions and which arguments have
to be included in the transcript of host call operations, computed out of custom
tags and the component ABI convention.
- [`starstream-interleaving-spec/`](starstream-interleaving-spec/) - Executable Lean
  specification shared by Rust trace replay and the
  [circuit refinement proofs](starstream-interleaving-prover/refinement/).

Interfaces:

- [`website/`] - Documentation website and web sandbox.
- `starstream-cli/` - Unified Starstream compiler and tooling CLI.
  - Frontend to Wasm compiler, formatter, language server, and so on.
  - Run `./starstream --help` for usage instructions, or see the
    [CLI docs](./docs/cli.md) for the full command reference.
- [`vscode-starstream/`] - Extension for [Visual Studio Code].
  - TODO: Publish to marketplace & OpenVSIX.
- `zed-starstream/` - Extension for [Zed].
  - TODO: Publish.

[`website/`]: ./website/README.md
[`vscode-starstream/`]: ./vscode-starstream/README.md
[LSP]: https://microsoft.github.io/language-server-protocol/
[Tree-sitter]: https://tree-sitter.github.io/tree-sitter/
[grammar]: ./tree-sitter-starstream/grammar.js
[Visual Studio Code]: https://code.visualstudio.com/
[Zed]: https://zed.dev/

## Proof circuit

The proving runtime and standalone interleaving prover use
[Nightstream DR-041](https://github.com/LFDT-Nightstream/Nightstream/pull/30).
Each submission contains one execution. The CBOR fields and compressed
argument encoding are unchanged. The circuit uses different keys and
produces different proof bytes. This verifier rejects DR-040 proofs.

### Native create benchmark

Run `scripts/benchmark-create /tmp/create` with a new directory on macOS
or Linux. It requires Python 3 and `/usr/bin/time`. The script fetches the
pinned Nightstream checkout and runs the release ledger with its normal
prover settings. Each `authorized_amount.create()` call proves the coordinator,
the new UTXO and interleaving together. After a cold call it takes two warm
samples, adding a third if the first two differ by more than 10% of the faster time.

The script checks that each submission matches the cold one byte for byte
and verifies the saved transaction in a separate process. The output includes
`authorized-amount.wasm`, `create.cbor` and `measurements.json`. Timings cover
capture through the first ledger verification, including CBOR encoding and
decoding. Peak RSS includes setup and excludes the separate replay.

To check the same workflow without keeping the files, run the self-contained
test after `scripts/fetch-nightstream`. It creates a temporary directory
and verifies the saved transaction with a fresh verifier.

```sh
cargo test --locked --release -p starstream-ledger --test proving benchmark::create -- --ignored --exact
```

For linked spends, run `scripts/fetch-nightstream` followed by
`cargo test --locked --release -p starstream-ledger --test proving coin::three_spends_of_change -- --ignored --exact`.
Starting from a trusted issuance of 100, the test verifies three payments
of 10 with one joint proof per spend. It also rejects a stale snapshot.

## Tests

```bash
# Run all tests
cargo test
```

### Snapshot tests

We co-locate snapshot tests with the parsers they exercise. Each module (`expression`, `statement`, `program`, …) exposes a tiny helper macro that:

- takes an `indoc!` snippet for readability,
- parses it with the module’s own `parser()` function, and
- records the full `Debug` output of the AST using `insta::assert_debug_snapshot!`.

Snapshots live under `starstream-compiler/src/parser/**/snapshots/` right next to the code. The snapshot headers include the literal source (via the Insta `description` field), so reviews don’t need to cross-reference input files.

```bash
# run unit + snapshot tests
cargo test

# (optional) focused snapshot cycle
cargo insta test
cargo insta review
cargo insta accept

# clean up renamed/removed snapshots in one go
cargo insta test --unreferenced delete --accept
```

Because the helpers sit in the modules themselves, adding a new grammar rule is as simple as writing another `#[test]` in that module and feeding the helper macro a snippet.

## Formalities

- [Code of Conduct](./CODE_OF_CONDUCT.md)
- [Contributing guidelines](./CONTRIBUTING.md)
- [Security policy](./SECURITY.md)
- [Maintainers list](./MAINTAINERS.md)
- License: [Apache-2.0](./LICENSE) or [MIT](./LICENSE-MIT) at your option
