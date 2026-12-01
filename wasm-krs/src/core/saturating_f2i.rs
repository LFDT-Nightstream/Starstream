//! WebAssembly `nontrapping-float-to-int-conversions` (`saturating-float-to-int`)
//! extension syntax.

use crate::core::PlainInstr;

#[k::constructors(sort = PlainInstr, result = k::KResult)]
#[rustfmt::skip]
pub enum SaturatingFloatToIntInstr {
    #[k::syntax("i32.trunc_sat_f32_s")] I32TruncSatF32S(),
    #[k::syntax("i32.trunc_sat_f32_u")] I32TruncSatF32U(),
    #[k::syntax("i32.trunc_sat_f64_s")] I32TruncSatF64S(),
    #[k::syntax("i32.trunc_sat_f64_u")] I32TruncSatF64U(),
    #[k::syntax("i64.trunc_sat_f32_s")] I64TruncSatF32S(),
    #[k::syntax("i64.trunc_sat_f32_u")] I64TruncSatF32U(),
    #[k::syntax("i64.trunc_sat_f64_s")] I64TruncSatF64S(),
    #[k::syntax("i64.trunc_sat_f64_u")] I64TruncSatF64U(),
}
