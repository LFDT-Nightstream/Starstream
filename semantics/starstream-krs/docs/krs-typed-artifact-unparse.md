# Unparse typed artifacts with a definition's grammar

Starstream's Core emitter produces a `wasm-krs` module term.
The emitter needs to serialize that term to WAT at the output boundary.
The grammar already describes the spelling of each constructor, including Wasm tokens, instruction sequences, and inline exports.

At k-rust `69d19e5b4ad58098c3338947be32229ab6a20e2c`, the TypeScript `parseProgram` binding reads source text using a definition and returns a typed term.
`printKast` prints KAST notation.
The Rust execution library can render a term through a loaded definition's grammar with `Semantics::unparse`.
Expose that operation to typed Wasm callers so the Starstream emitter can use the same grammar when writing its artifact.

The operation should accept a definition, the typed term and its sort, and return surface text with unparse diagnostics.
The term transport should distinguish constructors with the same short name and preserve exact integer tokens.
It should diagnose an invalid term or a missing surface production at the requested sort.

The checked `add.star` fixture supplies a concrete control.
The emitter produces a `Module` with an exported function and checked signed addition.
Printing it with the Core Wasm syntax and parsing the emitted WAT should recover the same normalized term.
The external engine comparison should continue returning `42` for `add(-23, 65)` and trapping on both signed overflow inputs.
The [Core execution corpus](../emit-wasm/kink/typed-core/README.md) exercises the same artifact with the current scoped serializer.
