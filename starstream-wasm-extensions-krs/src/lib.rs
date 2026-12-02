//! Starstream-specific WebAssembly & Component Model extensions on top of
//! [`wasm_krs`].
//!
//! Extends `wasm_krs::component::CompExternName` with Component Model
//! extern-name qualifiers used by `starstream-to-wasm` and `starstream-runtime`:
//! - `(implements "...")` (`wasm_component_model_implements(true)`)
//! - `(version-suffix "...")`
//! - `(external-id "...")`
//!
//! Composed with `wasm-krs` via `[package.metadata.krs.definitions.main]`:
//! `dependencies = ["wasm-krs:main"]`.

use wasm_krs::component::CompExternName;
use wasm_krs::lexical::WasmString;
use wasm_krs::semantics::component::DecodeCompExternName;
use wasm_krs::semantics::tokens::DecodeWasmString;

k::sorts! {
    // Non-empty sequence of qualifiers on a `CompExternName`.
    CompExternNameAttrs;
    // Single qualifier on a `CompExternName`.
    CompExternNameAttr: CompExternNameAttrs;
}

/// Non-empty sequence of qualifiers on a `CompExternName` (`CompExternNameAttr+`).
#[k::constructors(sort = CompExternNameAttrs, result = k::KResult)]
#[k::precedence(right (Cons))]
#[rustfmt::skip]
pub enum CompExternNameAttrsSeq {
    #[k::syntax("{head} {tail}")]
    Cons { head: CompExternNameAttr, tail: CompExternNameAttrs },
}

/// Optional qualifiers attached to a Component Model extern name.
#[k::constructors(sort = CompExternNameAttr, result = k::KResult)]
#[rustfmt::skip]
pub enum CompExternNameAttrSyntax {
    /// Component Model `implements` proposal (`(implements "...")`).
    #[k::syntax("(implements {name})")]
    Implements { name: WasmString },
    /// Component Model `version-suffix` qualifier (`(version-suffix "...")`).
    #[k::syntax("(version-suffix {suffix})")]
    VersionSuffix { suffix: WasmString },
    /// Starstream / Component Model `external-id` qualifier (`(external-id "...")`).
    #[k::syntax("(external-id {id})")]
    ExternalId { id: WasmString },
}

/// Component extern name with one or more qualifiers (bare `"name"` is a
/// `CompExternName` in `wasm_krs` via `impl CompExternName for WasmString`).
#[k::constructors(sort = CompExternName, result = k::KResult)]
#[rustfmt::skip]
pub enum CompExternNameSyntax {
    #[k::syntax("{name} {attrs}")]
    ExternName {
        name: WasmString,
        attrs: CompExternNameAttrs,
    },
}

k::equations! {
    for DecodeCompExternName;
    dcen_attr: CompExternNameSyntax::ExternName(s, _) => DecodeWasmString(s);
}

#[cfg(test)]
mod tests {
    #[test]
    fn host_descriptors_register_without_error() {
        let count = k::host_descriptors().count();
        assert!(
            count > 0,
            "expected registered KRS descriptors from starstream-wasm-extensions-krs + wasm-krs"
        );
    }
}
