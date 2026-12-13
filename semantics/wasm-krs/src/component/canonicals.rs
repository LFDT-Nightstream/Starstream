//! WebAssembly Component Model canonical ABI lifting/lowering syntax.
//!
//! Covers `(canon lift ...)`, `(canon lower ...)`, and canonical options
//! (`string-encoding=utf8|utf16|latin1+utf16`, `(memory ...)`, `(realloc ...)`,
//! `(post-return ...)`).

use crate::component::{
    CanonLiftExpr, CanonLowerExpr, CanonOpt, CanonOpts, CompFuncRef, CompFuncSig,
    CompInlineExports, ComponentField, CoreFuncRef,
};
use crate::lexical::{Index, WasmId, WasmString};

/// Core function reference in `canon lift`: `(core func <idx>)` or `(core func <inst> <name>)`.
#[k::constructors(sort = CoreFuncRef, result = k::KResult)]
#[rustfmt::skip]
pub enum CoreFuncRefSyntax {
    #[k::syntax("(core func {idx})")]
    Index { idx: Index },
    #[k::syntax("(core func {inst} {name})")]
    Export { inst: Index, name: WasmString },
}

/// Component function reference in `canon lower`: `(func <idx>)` or `(func <inst> <name>)`.
#[k::constructors(sort = CompFuncRef, result = k::KResult)]
#[rustfmt::skip]
pub enum CompFuncRefSyntax {
    #[k::syntax("(func {idx})")]
    Index { idx: Index },
    #[k::syntax("(func {inst} {name})")]
    Export { inst: Index, name: WasmString },
}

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
    #[k::syntax("(memory (core memory {inst} {name}))")]
    MemoryAlias { inst: Index, name: WasmString },
    #[k::syntax("(realloc {func})")]
    Realloc { func: Index },
    #[k::syntax("(realloc (core func {inst} {name}))")]
    ReallocAlias { inst: Index, name: WasmString },
    #[k::syntax("(post-return {func})")]
    PostReturn { func: Index },
    #[k::syntax("(post-return (core func {inst} {name}))")]
    PostReturnAlias { inst: Index, name: WasmString },
}

/// `(canon lift <core-func-ref> <opt>*)` clause.
#[k::constructors(sort = CanonLiftExpr, result = k::KResult)]
#[rustfmt::skip]
pub enum CanonLiftExprSyntax {
    #[k::syntax("(canon lift {func})")]
    Plain { func: CoreFuncRef },
    #[k::syntax("(canon lift {func} {opts})")]
    WithOpts { func: CoreFuncRef, opts: CanonOpts },
}

/// `(canon lower <comp-func-ref> <opt>*)` clause.
#[k::constructors(sort = CanonLowerExpr, result = k::KResult)]
#[rustfmt::skip]
pub enum CanonLowerExprSyntax {
    #[k::syntax("(canon lower {func})")]
    Plain { func: CompFuncRef },
    #[k::syntax("(canon lower {func} {opts})")]
    WithOpts { func: CompFuncRef, opts: CanonOpts },
}

/// `canon lift` and `canon lower` component fields (both explicit and inline-type forms,
/// with optional inline `(export "name")+` abbreviations on lifted functions).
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

    // -- canon lift with inline `(export "name")+` --
    #[k::syntax("(func {exports} (type {ty}) {lift})")]
    LiftTypeExport {
        exports: CompInlineExports,
        ty: Index,
        lift: CanonLiftExpr,
    },
    #[k::syntax("(func {id} {exports} (type {ty}) {lift})")]
    LiftTypeNamedExport {
        id: WasmId,
        exports: CompInlineExports,
        ty: Index,
        lift: CanonLiftExpr,
    },
    #[k::syntax("(func {exports} {lift})")]
    LiftInlineEmptyExport {
        exports: CompInlineExports,
        lift: CanonLiftExpr,
    },
    #[k::syntax("(func {id} {exports} {lift})")]
    LiftInlineNamedEmptyExport {
        id: WasmId,
        exports: CompInlineExports,
        lift: CanonLiftExpr,
    },
    #[k::syntax("(func {exports} {sig} {lift})")]
    LiftInlineExport {
        exports: CompInlineExports,
        sig: CompFuncSig,
        lift: CanonLiftExpr,
    },
    #[k::syntax("(func {id} {exports} {sig} {lift})")]
    LiftInlineNamedExport {
        id: WasmId,
        exports: CompInlineExports,
        sig: CompFuncSig,
        lift: CanonLiftExpr,
    },

    // -- canon lower (lowering a component func to a core func) --
    #[k::syntax("(core func {lower})")]
    Lower { lower: CanonLowerExpr },
    #[k::syntax("(core func {id} {lower})")]
    LowerNamed { id: WasmId, lower: CanonLowerExpr },
}
