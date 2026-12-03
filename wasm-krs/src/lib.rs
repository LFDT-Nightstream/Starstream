//! Modular KRS (`k`) concrete WAT syntax definition for Core WebAssembly and
//! the WebAssembly Component Model, scoped to Starstream and Nightstream.
//!
//! See the crate `README.md` for reference sources, extension coverage, and
//! KRS grammar design details.

#[cfg(not(wasm_mode = "core_syntax"))]
pub mod component;
pub mod core;
pub mod lexical;
#[cfg(not(wasm_mode = "core_syntax"))]
pub mod script;
#[cfg(not(wasm_mode = "core_syntax"))]
pub mod semantics;

k::sorts! {
    // Top-level WAT / WAST document: a single `(module ...)`, `(component ...)`,
    // or a multi-command WAST execution script.
    WasmDocument;
    // A single top-level WAST script command (`Module`, `Component`, `register`,
    // `invoke`, `assert_return`, `assert_trap`).
    ScriptCmd: WasmDocument;
}

#[cfg(test)]
mod tests {
    #[test]
    fn host_descriptors_register_without_error() {
        let count = k::host_descriptors().count();
        assert!(count > 0, "expected registered KRS syntax descriptors");
    }
}
