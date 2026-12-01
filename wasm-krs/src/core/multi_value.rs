//! WebAssembly `multi-value` extension syntax.
//!
//! Generalizes function and structured-block type uses (`TypeUse`) to arbitrary
//! sequences of `(param ...)` and `(result ...)` declarations, optionally paired
//! with an explicit `(type <idx>)` reference.

use crate::core::{Params, Results, TypeUse};
use crate::lexical::Index;

/// Concrete WAT type uses supporting arbitrary multi-parameter / multi-result
/// block and function signatures.
#[k::constructors(sort = TypeUse, result = k::KResult)]
#[rustfmt::skip]
pub enum MultiValueTypeUse {
    /// Explicit type reference with optional inline params/results:
    /// `(type 0)`, `(type $t) (param i32) (result i32 i64)`.
    #[k::syntax("(type {ty}) {params} {results}")]
    Explicit {
        ty: Index,
        params: Params,
        results: Results,
    },

    /// Inline signature without an explicit `(type ...)`:
    /// empty, `(result i32)`, `(param i32 i64) (result i32 i64)`, etc.
    #[k::syntax("{params} {results}")]
    Inline { params: Params, results: Results },
}
