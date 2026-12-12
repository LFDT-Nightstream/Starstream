
script fn shl_i8(a: i8, b: i8) -> i8 { a << b }
script fn shr_i8(a: i8, b: i8) -> i8 { a >> b }
script fn shl_u8(a: u8, b: u8) -> u8 { a << b }
script fn shr_u8(a: u8, b: u8) -> u8 { a >> b }
script fn shl_i16(a: i16, b: i16) -> i16 { a << b }
script fn shr_u16(a: u16, b: u16) -> u16 { a >> b }
script fn shr_i32(a: i32, b: i32) -> i32 { a >> b }
script fn shr_u32(a: u32, b: u32) -> u32 { a >> b }
script fn bitops_i8(a: i8, b: i8) -> i8 { (a & b) | (a ^ b) }
