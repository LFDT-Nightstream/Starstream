//! Folded S-expression concrete WAT syntax (Wasm spec §6.5.6).
//!
//! Because `FoldedSyntax::Plain` / `PlainArgs` wrap the open sort `PlainInstr`,
//! every Core Wasm extension that adds instructions to `PlainInstr`
//! automatically gains folded S-expression form (e.g.
//! `(i32.add (i32.const 1) (i32.const 2))` or `(return_call 9)`).

use crate::core::{
    BlockBody, FoldedElse, FoldedIfPrefix, FoldedIfTail, FoldedInstr, FoldedInstrs, FoldedThen,
    Instrs, PlainInstr, TypeUse,
};
use crate::lexical::WasmId;

/// Combined `<typeuse> <foldedinstr>+` prefix inside a folded `(if ...)`.
#[k::constructors(sort = FoldedIfPrefix, result = k::KResult)]
#[rustfmt::skip]
pub enum FoldedIfPrefixSyntax {
    #[k::syntax("{ty} {cond}")]
    TypedCond { ty: TypeUse, cond: FoldedInstrs },
}

/// `(then <instr>*)` branch of a folded `(if ...)`.
#[k::constructors(sort = FoldedThen, result = k::KResult)]
#[rustfmt::skip]
pub enum FoldedThenSyntax {
    #[k::syntax("(then)")]
    Empty(),
    #[k::syntax("(then {body})")]
    Body { body: Instrs },
}

/// `(else <instr>*)` branch of a folded `(if ...)`.
#[k::constructors(sort = FoldedElse, result = k::KResult)]
#[rustfmt::skip]
pub enum FoldedElseSyntax {
    #[k::syntax("(else)")]
    Empty(),
    #[k::syntax("(else {body})")]
    Body { body: Instrs },
}

/// `(then ...) (else ...)` pair inside a folded `(if ...)`.
#[k::constructors(sort = FoldedIfTail, result = k::KResult)]
#[rustfmt::skip]
pub enum FoldedIfTailSyntax {
    #[k::syntax("{then_branch} {else_branch}")]
    ThenElse {
        then_branch: FoldedThen,
        else_branch: FoldedElse,
    },
}

#[k::constructors(sort = FoldedInstr, result = k::KResult)]
#[rustfmt::skip]
pub enum FoldedSyntax {
    /// Folded plain instruction with no folded operands: `(i32.const 0)`.
    #[k::syntax("({instr})")]
    Plain { instr: PlainInstr },

    /// Folded plain instruction with folded operands: `(i32.add (i32.const 1) (i32.const 2))`.
    #[k::syntax("({instr} {args})")]
    PlainArgs { instr: PlainInstr, args: FoldedInstrs },

    /// Folded unnamed `block`: `(block)` or `(block <typeuse>? <instr>*)`.
    #[k::syntax("(block)")]
    BlockEmpty(),
    #[k::syntax("(block {body})")]
    Block { body: BlockBody },

    /// Folded labeled `block`: `(block $label)` or `(block $label <typeuse>? <instr>*)`.
    #[k::syntax("(block {label})")]
    BlockNamedEmpty { label: WasmId },
    #[k::syntax("(block {label} {body})")]
    BlockNamed { label: WasmId, body: BlockBody },

    /// Folded unnamed `loop`: `(loop)` or `(loop <typeuse>? <instr>*)`.
    #[k::syntax("(loop)")]
    LoopEmpty(),
    #[k::syntax("(loop {body})")]
    Loop { body: BlockBody },

    /// Folded labeled `loop`: `(loop $label)` or `(loop $label <typeuse>? <instr>*)`.
    #[k::syntax("(loop {label})")]
    LoopNamedEmpty { label: WasmId },
    #[k::syntax("(loop {label} {body})")]
    LoopNamed { label: WasmId, body: BlockBody },

    /// Folded `if`: `(if $label? <typeuse>? <foldedinstr>* (then ...) (else ...)?)`.
    #[k::syntax("(if {tail})")]
    If { tail: FoldedIfTail },
    #[k::syntax("(if {prefix} {tail})")]
    IfPrefix {
        prefix: FoldedIfPrefix,
        tail: FoldedIfTail,
    },
    #[k::syntax("(if {label} {tail})")]
    IfNamed { label: WasmId, tail: FoldedIfTail },
    #[k::syntax("(if {label} {prefix} {tail})")]
    IfNamedPrefix {
        label: WasmId,
        prefix: FoldedIfPrefix,
        tail: FoldedIfTail,
    },
}
