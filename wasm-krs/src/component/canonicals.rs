//! WebAssembly Component Model canonical ABI lifting/lowering syntax.
//!
//! Covers `(canon lift ...)`, `(canon lower ...)`, and canonical options
//! (`string-encoding=utf8|utf16|latin1+utf16`, `(memory ...)`, `(realloc ...)`,
//! `(post-return ...)`).

use crate::component::{
    CanonLiftExpr, CanonLowerExpr, CanonOpt, CanonOpts, CompFuncSig, ComponentField,
};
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

/// `(canon lift (core func <idx>) <opt>*)` clause.
#[k::constructors(sort = CanonLiftExpr, result = k::KResult)]
#[rustfmt::skip]
pub enum CanonLiftExprSyntax {
    #[k::syntax("(canon lift (core func {func}))")]
    Plain { func: Index },
    #[k::syntax("(canon lift (core func {func}) {opts})")]
    WithOpts { func: Index, opts: CanonOpts },
}

/// `(canon lower (func <idx>) <opt>*)` clause.
#[k::constructors(sort = CanonLowerExpr, result = k::KResult)]
#[rustfmt::skip]
pub enum CanonLowerExprSyntax {
    #[k::syntax("(canon lower (func {func}))")]
    Plain { func: Index },
    #[k::syntax("(canon lower (func {func}) {opts})")]
    WithOpts { func: Index, opts: CanonOpts },
}

/// `canon lift` and `canon lower` component fields (both explicit and inline-type forms).
#[k::constructors(sort = ComponentField, result = k::KResult)]
#[rustfmt::skip]
pub enum CanonicalFieldSyntax {
    // -- canon lift (lifting a core func to a component func) --
    #[k::syntax("(func (type {ty}) {lift})")]
    LiftType { ty: Index, lift: CanonLiftExpr },
    #[k::syntax("(func {id} (type {ty}) {lift})")]
    LiftTypeNamed {
        id: WasmId,
        ty: Index,
        lift: CanonLiftExpr,
    },
    #[k::syntax("(func {lift})")]
    LiftInlineEmpty { lift: CanonLiftExpr },
    #[k::syntax("(func {id} {lift})")]
    LiftInlineNamedEmpty { id: WasmId, lift: CanonLiftExpr },
    #[k::syntax("(func {sig} {lift})")]
    LiftInline {
        sig: CompFuncSig,
        lift: CanonLiftExpr,
    },
    #[k::syntax("(func {id} {sig} {lift})")]
    LiftInlineNamed {
        id: WasmId,
        sig: CompFuncSig,
        lift: CanonLiftExpr,
    },

    // -- canon lower (lowering a component func to a core func) --
    #[k::syntax("(core func {lower})")]
    Lower { lower: CanonLowerExpr },
    #[k::syntax("(core func {id} {lower})")]
    LowerNamed { id: WasmId, lower: CanonLowerExpr },
}
