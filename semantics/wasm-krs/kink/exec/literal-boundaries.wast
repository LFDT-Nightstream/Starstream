(module
  (func (export "bounds") (result i32 i32 i64 i64)
    i32.const 4_294_967_295
    i32.const -0x8000_0000
    i64.const 0xffff_ffff_ffff_ffff
    i64.const -9_223_372_036_854_775_808))
(assert_return (invoke "bounds")
  (i32.const 0xffff_ffff) (i32.const -2147483648)
  (i64.const 18446744073709551615) (i64.const -0x8000_0000_0000_0000))
