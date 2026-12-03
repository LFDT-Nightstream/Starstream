//! Bounds and modulus of Starstream integer types.

use k::builtin::Int;
use starstream_syntax::{Integer, IntegerType};

#[k::function(total, internal)]
pub fn Minimum(width: k::Term<IntegerType>) -> k::Term<Int>;

#[k::function(total, internal)]
pub fn Modulus(width: k::Term<IntegerType>) -> k::Term<Int>;

#[k::function(total, internal)]
pub fn BitWidth(width: k::Term<IntegerType>) -> k::Term<Int>;

k::equations! {
    for Minimum;
    use Integer::*;
    signed8: (I8()) => -128;
    signed16: (I16()) => -32768;
    signed32: (I32()) => -2147483648;
    signed64: (I64()) => -9223372036854775808;
    unsigned8: (U8()) => 0;
    unsigned16: (U16()) => 0;
    unsigned32: (U32()) => 0;
    unsigned64: (U64()) => 0;
}

k::equations! {
    for Modulus;
    use Integer::*;
    signed8_modulus: (I8()) => 256;
    signed16_modulus: (I16()) => 65536;
    signed32_modulus: (I32()) => 4294967296;
    signed64_modulus: (I64()) => 18446744073709551616;
    unsigned8_modulus: (U8()) => 256;
    unsigned16_modulus: (U16()) => 65536;
    unsigned32_modulus: (U32()) => 4294967296;
    unsigned64_modulus: (U64()) => 18446744073709551616;
}

k::equations! {
    for BitWidth;
    use Integer::*;
    signed8_bits: (I8()) => 8;
    signed16_bits: (I16()) => 16;
    signed32_bits: (I32()) => 32;
    signed64_bits: (I64()) => 64;
    unsigned8_bits: (U8()) => 8;
    unsigned16_bits: (U16()) => 16;
    unsigned32_bits: (U32()) => 32;
    unsigned64_bits: (U64()) => 64;
}
