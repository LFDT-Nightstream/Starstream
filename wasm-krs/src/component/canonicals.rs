//! WebAssembly Component Model canonical ABI lifting/lowering syntax.
//!
//! Covers `(canon lift ...)`, `(canon lower ...)`, and canonical options
//! (`string-encoding=utf8|utf16|latin1+utf16`, `(memory ...)`, `(realloc ...)`,
//! `(post-return ...)`).

use crate::component::{CanonOpt, CanonOpts, CompParams, CompResults, ComponentField};
use crate::lexical::{Index, WasmId};

/// Canonical ABI options for `canon lift` and `canon lower`.
#[k::constructors(sort = CanonOpt, result = k::KResult)]
#[rustfmt::skip]
pub enum CanonOptSyntax {
    #[k::syntax("string-encoding=utf8")]
    Utf8(),
    #[k::syntax("string-encoding=utf16")]
    Utf16(),
    #[k::syntax("string-encoding=latin1+utf16")]
    Latin1Utf16(),
    #[k::syntax("(memory {mem})")]
    Memory { mem: Index },
    #[k::syntax("(realloc {func})")]
    Realloc { func: Index },
    #[k::syntax("(post-return {func})")]
    PostReturn { func: Index },
}

/// `canon lift` and `canon lower` component fields (both explicit and inline-type forms).
#[k::constructors(sort = ComponentField, result = k::KResult)]
#[rustfmt::skip]
pub enum CanonicalFieldSyntax {
    // -- canon lift (lifting a core func to a component func) --
    #[k::syntax("(func (type {ty}) (canon lift (core func {func}) {opts}))")]
    LiftType {
        ty: Index,
        func: Index,
        opts: CanonOpts,
    },
    #[k::syntax("(func {id} (type {ty}) (canon lift (core func {func}) {opts}))")]
    LiftTypeNamed {
        id: WasmId,
        ty: Index,
        func: Index,
        opts: CanonOpts,
    },
    #[k::syntax("(func {params} {results} (canon lift (core func {func}) {opts}))")]
    LiftInline {
        params: CompParams,
        results: CompResults,
        func: Index,
        opts: CanonOpts,
    },
    #[k::syntax("(func {id} {params} {results} (canon lift (core func {func}) {opts}))")]
    LiftInlineNamed {
        id: WasmId,
        params: CompParams,
        results: CompResults,
        func: Index,
        opts: CanonOpts,
    },

    // -- canon lower (lowering a component func to a core func) --
    #[k::syntax("(core func (canon lower (func {func}) {opts}))")]
    Lower { func: Index, opts: CanonOpts },
    #[k::syntax("(core func {id} (canon lower (func {func}) {opts}))")]
    LowerNamed {
        id: WasmId,
        func: Index,
        opts: CanonOpts,
    },
}
