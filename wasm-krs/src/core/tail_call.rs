//! WebAssembly `tail-call` extension syntax.
//!
//! Actively emitted by `starstream-to-wasm` for coroutine yields and effect
//! handlers, and proved in Nightstream's `neo-wasm`.

use crate::core::{PlainInstr, TypeUse};
use crate::lexical::Index;

#[k::constructors(sort = PlainInstr, result = k::KResult)]
#[rustfmt::skip]
pub enum TailCallInstr {
    #[k::syntax("return_call {func}")]
    ReturnCall { func: Index },

    #[k::syntax("return_call_indirect")]
    ReturnCallIndirectEmpty(),

    #[k::syntax("return_call_indirect {ty}")]
    ReturnCallIndirect { ty: TypeUse },

    #[k::syntax("return_call_indirect {table}")]
    ReturnCallIndirectTableEmpty { table: Index },

    #[k::syntax("return_call_indirect {table} {ty}")]
    ReturnCallIndirectTable { table: Index, ty: TypeUse },
}
