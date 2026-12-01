//! Modular KRS (`k`) concrete WAT syntax definition for Core WebAssembly and
//! the WebAssembly Component Model, scoped to Starstream and Nightstream.
//!
//! See the crate `README.md` for reference sources, extension coverage, and
//! KRS grammar design details.

pub mod component;
pub mod core;
pub mod lexical;

use k::builtin::KSequence;

k::sorts! {
    // Top-level WAT document: either a Core Wasm `(module ...)` or a
    // Component Model `(component ...)`.
    WasmDocument;
}

/// Minimal syntax-checking configuration that holds a parsed `WasmDocument` in `<k>`.
#[k::configuration]
pub struct WasmSyntaxMachine {
    #[k::cell]
    pub k: KSequence,
}

impl WasmSyntaxMachine {
    #[k::init]
    pub fn init(pgm: WasmDocument) -> Self {
        Self { k: k::k![pgm] }
    }
}

/// Any parsed `WasmDocument` sitting in `<k>` is an accepted (`finished`) end.
#[k::end(finished)]
pub fn parsed(
    doc: WasmDocument,
    k::cells! {
        k: k::configuration::KCell(doc),
        ..
    }: WasmSyntaxMachine,
) {
}

#[cfg(test)]
mod tests {
    #[test]
    fn host_descriptors_register_without_error() {
        let count = k::host_descriptors().count();
        assert!(count > 0, "expected registered KRS syntax descriptors");
    }
}
