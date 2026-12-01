//! Folded S-expression concrete WAT syntax (Wasm spec §6.5.6).
//!
//! Because `FoldedSyntax::Plain` wraps the open sort `PlainInstr`, every Core
//! Wasm extension that adds instructions to `PlainInstr` automatically gains
//! folded S-expression form (e.g. `(i32.add (i32.const 1) (i32.const 2))` or
//! `(return_call 9)`).

use crate::core::{FoldedInstr, FoldedInstrs, Instrs, PlainInstr, TypeUse};
use crate::lexical::WasmId;

#[k::constructors(sort = FoldedInstr, result = k::KResult)]
#[rustfmt::skip]
pub enum FoldedSyntax {
    /// Folded plain instruction: `(<plaininstr> <foldedinstr>*)`.
    #[k::syntax("({instr} {args})")]
    Plain { instr: PlainInstr, args: FoldedInstrs },

    /// Folded unnamed `block`: `(block <typeuse> <instr>*)`.
    #[k::syntax("(block {ty} {body})")]
    Block { ty: TypeUse, body: Instrs },

    /// Folded labeled `block`: `(block $label <typeuse> <instr>*)`.
    #[k::syntax("(block {label} {ty} {body})")]
    BlockNamed { label: WasmId, ty: TypeUse, body: Instrs },

    /// Folded unnamed `loop`: `(loop <typeuse> <instr>*)`.
    #[k::syntax("(loop {ty} {body})")]
    Loop { ty: TypeUse, body: Instrs },

    /// Folded labeled `loop`: `(loop $label <typeuse> <instr>*)`.
    #[k::syntax("(loop {label} {ty} {body})")]
    LoopNamed { label: WasmId, ty: TypeUse, body: Instrs },

    /// Folded `if` without `else`:
    /// `(if <typeuse> <foldedinstr>* (then <instr>*))`.
    #[k::syntax("(if {ty} {cond} (then {then_body}))")]
    If {
        ty: TypeUse,
        cond: FoldedInstrs,
        then_body: Instrs,
    },

    /// Folded labeled `if` without `else`:
    /// `(if $label <typeuse> <foldedinstr>* (then <instr>*))`.
    #[k::syntax("(if {label} {ty} {cond} (then {then_body}))")]
    IfNamed {
        label: WasmId,
        ty: TypeUse,
        cond: FoldedInstrs,
        then_body: Instrs,
    },

    /// Folded `if`/`else`:
    /// `(if <typeuse> <foldedinstr>* (then <instr>*) (else <instr>*))`.
    #[k::syntax("(if {ty} {cond} (then {then_body}) (else {else_body}))")]
    IfElse {
        ty: TypeUse,
        cond: FoldedInstrs,
        then_body: Instrs,
        else_body: Instrs,
    },

    /// Folded labeled `if`/`else`:
    /// `(if $label <typeuse> <foldedinstr>* (then <instr>*) (else <instr>*))`.
    #[k::syntax("(if {label} {ty} {cond} (then {then_body}) (else {else_body}))")]
    IfElseNamed {
        label: WasmId,
        ty: TypeUse,
        cond: FoldedInstrs,
        then_body: Instrs,
        else_body: Instrs,
    },
}
