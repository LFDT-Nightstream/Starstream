//! WebAssembly `sign-extension-ops` extension syntax.
//!
//! Emitted by `starstream-to-wasm` and proved in Nightstream's `neo-wasm`.

use crate::core::PlainInstr;

#[k::constructors(sort = PlainInstr, result = k::KResult)]
#[rustfmt::skip]
pub enum SignExtensionInstr {
    #[k::syntax("i32.extend8_s")] I32Extend8S(),
    #[k::syntax("i32.extend16_s")] I32Extend16S(),
    #[k::syntax("i64.extend8_s")] I64Extend8S(),
    #[k::syntax("i64.extend16_s")] I64Extend16S(),
    #[k::syntax("i64.extend32_s")] I64Extend32S(),
}
