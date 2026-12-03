;; Line comment before module
;;
(; Block comment before module ;)
(;;)
(; Block comment ; with ; semicolons ;)
(module $lex_mod
	;; Various $id characters, numeric formats, floats, and string escapes
  (memory 1)
  (data (i32.const 0) "str\t\n\r\'\"\\\04\00\u{1f600}")
  (func $f-0_1.aA!#$%&'*+-./<=>?@\^_`|~ (export "str\t\n\r\'\"\\\04\00")
    (export "")
    (local $x i32)
    (local $y i64)
    (local $a f32)
    (local $b f64)
    i32.const 0
    i32.const 1_000_000
    i32.const +42
    i32.const -42
    i32.const 0x1a_2B
    i32.const +0xff
    i32.const -0x10_00
    drop drop drop drop drop drop drop
    i64.const 9_223_372_036_854_775_807
    i64.const -0x8000_0000_0000_0000
    drop drop
    f32.const 0
    f32.const -1
    f32.const 3.14_15
    f32.const 1.
    f32.const +2.5e-3
    f32.const -1e+10
    f32.const 1e5
    f32.const 2E+3
    f32.const 0x1.fp-2
    f32.const -0x1a.p+4
    f32.const 0x1P+2
    f32.const 0x1.8
    f32.const 0x1p0
    f32.const inf
    f32.const +inf
    f32.const -inf
    f32.const nan
    f32.const +nan
    f32.const -nan
    f32.const nan:0x20_0000
    f32.const -nan:0x1
    drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop drop
  )
)
