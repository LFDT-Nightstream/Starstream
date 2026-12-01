//! WebAssembly `multi-value` extension syntax.
//!
//! Generalizes function and structured-block type uses (`TypeUse`) to arbitrary
//! sequences of `(param ...)` and `(result ...)` declarations, optionally paired
//! with an explicit `(type <idx>)` reference.
//!
//! Inline-only type uses (`Params`, `Results`, `ParamsResults`) are subsorts of
//! `TypeUse` in `core::mod`.

use crate::core::{ParamsResults, TypeUse};
use crate::lexical::Index;

/// Explicit `(type <idx>)` type uses, optionally accompanied by inline
/// multi-parameter / multi-result declarations.
#[k::constructors(sort = TypeUse, result = k::KResult)]
#[rustfmt::skip]
pub enum MultiValueTypeUse {
    /// Explicit type reference alone: `(type 0)`, `(type $t)`.
    #[k::syntax("(type {ty})")]
    Explicit { ty: Index },

    /// Explicit type reference with inline params and/or results:
    /// `(type $t) (param i32) (result i32 i64)`.
    #[k::syntax("(type {ty}) {sig}")]
    ExplicitSig { ty: Index, sig: ParamsResults },
}
