//! WebAssembly `custom-annotations` WAT syntax (`(@custom "name" ...)`).
//!
//! Used directly in Starstream WAT output for embedded component metadata
//! (`(@custom "component-type" (component ...))` and
//! `(@custom "wit-component-encoding" "\04\00")`).

use crate::core::{
    AnnotationPayload, AnnotationPayloadSort, AnnotationPayloads, AnnotationPayloadsSort,
    CustomAnnotation,
};
use crate::lexical::{NatLit, WasmId, WasmString};

k::sorts! {
    // Target section name for `(before ...)` / `(after ...)` custom section placement.
    CustomSectionAnchor;

    impl AnnotationPayloads for WasmString, NatLit, WasmId;
    impl AnnotationPayload for WasmString, NatLit, WasmId;
}

/// Section anchor keywords used in `(@custom "name" (after <anchor>) ...)`.
#[k::constructors(sort = CustomSectionAnchor, result = k::KResult)]
#[rustfmt::skip]
pub enum CustomSectionAnchorSyntax {
    #[k::syntax("first")] First(),
    #[k::syntax("last")] Last(),
    #[k::syntax("type")] Type(),
    #[k::syntax("import")] Import(),
    #[k::syntax("func")] Func(),
    #[k::syntax("table")] Table(),
    #[k::syntax("memory")] Memory(),
    #[k::syntax("global")] Global(),
    #[k::syntax("export")] Export(),
    #[k::syntax("start")] Start(),
    #[k::syntax("elem")] Elem(),
    #[k::syntax("code")] Code(),
    #[k::syntax("data")] Data(),
    #[k::syntax("datacount")] DataCount(),
}

/// Custom section annotations (`(@custom ...)`).
#[k::constructors(sort = CustomAnnotation, result = k::KResult)]
#[rustfmt::skip]
pub enum CustomAnnotationSyntax {
    /// Empty unplaced custom section: `(@custom "name")`.
    #[k::syntax("(@custom {name})")]
    CustomEmpty { name: WasmString },

    /// Unplaced custom section: `(@custom "name" <payload>+)`.
    #[k::syntax("(@custom {name} {payloads})")]
    Custom {
        name: WasmString,
        payloads: AnnotationPayloads,
    },

    /// Placed before a section: `(@custom "name" (before <section>) <payload>+)`.
    #[k::syntax("(@custom {name} (before {anchor}) {payloads})")]
    CustomBefore {
        name: WasmString,
        anchor: CustomSectionAnchor,
        payloads: AnnotationPayloads,
    },

    /// Placed after a section: `(@custom "name" (after <section>) <payload>+)`.
    #[k::syntax("(@custom {name} (after {anchor}) {payloads})")]
    CustomAfter {
        name: WasmString,
        anchor: CustomSectionAnchor,
        payloads: AnnotationPayloads,
    },
}
