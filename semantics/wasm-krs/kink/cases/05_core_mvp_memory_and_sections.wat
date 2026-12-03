(module $mvp_mem_sections
  (type (func))
  (type $t1 (func (param i32 i64) (result i32)))

  (import "env" "f0" (func (type 0)))
  (import "env" "f1" (func $imp_f (type $t1)))
  (import "env" "tb0" (table 1 funcref))
  (import "env" "tb1" (table $imp_t 1 4 funcref))
  (import "env" "m0" (memory 1))
  (import "env" "m1" (memory $imp_m 1 2))
  (import "env" "g0" (global i32))
  (import "env" "g1" (global $imp_g (mut i64)))

  (func (export "if0") (import "env" "if0") (type 0))
  (func $if1 (export "if1") (import "env" "if1") (param i32))
  (table (export "it0") (import "env" "it0") 1 funcref)
  (table $it1 (export "it1") (import "env" "it1") 1 2 funcref)
  (memory (export "im0") (import "env" "im0") 1)
  (memory $im1 (export "im1") (import "env" "im1") 1 2)
  (global (export "ig0") (import "env" "ig0") i32)
  (global $ig1 (export "ig1") (import "env" "ig1") (mut i32))

  (table (export "tbl_a") 2 funcref)
  (table $tbl_b (export "tbl_b") 2 8 funcref)
  (table (export "tbl_c") funcref (elem 0 1))
  (table $tbl_d (export "tbl_d") funcref (elem $mem_ops))

  (memory (export "mem_a") 1)
  (memory $mem_b (export "mem_b") 1 4)
  (memory (export "mem_c") (data "abc" "def"))
  (memory $mem_d (export "mem_d") (data "\01\02"))

  (global (export "ga") i32 (i32.const 1))
  (global $gb (export "gb") (mut i64) (i64.const 2))

  (func (export "anon_f") nop)
  (func $mem_ops (export "mem_ops")
    i32.const 0 i32.load drop
    i32.const 0 i32.load offset=4 drop
    i32.const 0 i32.load align=2 drop
    i32.const 0 i32.load offset=8 align=4 drop
    i32.const 0 i64.load drop
    i32.const 0 f32.load drop
    i32.const 0 f64.load drop
    i32.const 0 i32.load8_s drop
    i32.const 0 i32.load8_u drop
    i32.const 0 i32.load16_s drop
    i32.const 0 i32.load16_u drop
    i32.const 0 i64.load8_s drop
    i32.const 0 i64.load8_u drop
    i32.const 0 i64.load16_s drop
    i32.const 0 i64.load16_u drop
    i32.const 0 i64.load32_s drop
    i32.const 0 i64.load32_u drop
    i32.const 0 i32.const 1 i32.store
    i32.const 0 i64.const 1 i64.store
    i32.const 0 f32.const 1.0 f32.store
    i32.const 0 f64.const 1.0 f64.store
    i32.const 0 i32.const 1 i32.store8
    i32.const 0 i32.const 1 i32.store16
    i32.const 0 i64.const 1 i64.store8
    i32.const 0 i64.const 1 i64.store16
    i32.const 0 i64.const 1 i64.store32
    memory.size drop
    i32.const 1 memory.grow drop
  )

  (export "e_func" (func $mem_ops))
  (export "e_table" (table $tbl_b))
  (export "e_mem" (memory $mem_b))
  (export "e_glob" (global $gb))
  (start $mem_ops)

  (elem (i32.const 0) $mem_ops)
  (elem $e1 (offset i32.const 1) $mem_ops)
  (elem (table 0) (i32.const 0) $mem_ops)
  (elem $e2 (table $tbl_b) (offset i32.const 0) $mem_ops)

  (data (i32.const 0) "hello")
  (data $d1 (offset i32.const 8) "world")
  (data (memory 0) (i32.const 16) "foo")
  (data $d2 (memory $mem_b) (offset i32.const 24) "bar")
)
