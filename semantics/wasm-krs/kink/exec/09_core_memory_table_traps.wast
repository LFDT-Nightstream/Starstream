;; Core Wasm i64 sub-word memory ops, overlapping memory.copy / table.copy,
;; table.size / table.fill / table.grow max failure, externref, local.tee,
;; nop, drop, direct return_call, imported table, and OOB traps.

(module $provider
  (func $f10 (result i32) (i32.const 10))
  (func $f20 (result i32) (i32.const 20))
  (func $f30 (result i32) (i32.const 30))
  (table (export "tbl") 4 5 funcref)
  (elem (i32.const 0) $f10 $f20 $f30)
)
(register "prov" $provider)

(module
  (import "prov" "tbl" (table $t 4 5 funcref))
  (memory 1 1)
  (data (i32.const 0) "\01\02\03\04\05\06\07\08")
  (elem $pelem func $g1 $g2)

  (func $g1 (result i32) (i32.const 100))
  (func $g2 (result i32) (i32.const 200))
  (elem declare func $g1)

  ;; i64 load/store widths + i32.load16_s
  (func (export "mem_widths") (result i64 i64 i64 i64 i64 i64 i64 i32)
    (i64.store8 (i32.const 64) (i64.const 0xFF))
    (i64.store16 (i32.const 72) (i64.const 0x8001))
    (i64.store32 (i32.const 80) (i64.const 0x8000_0002))
    (i64.store (i32.const 88) (i64.const 0x0102_0304_0506_0708))
    (i64.load8_s (i32.const 64))
    (i64.load8_u (i32.const 64))
    (i64.load16_s (i32.const 72))
    (i64.load16_u (i32.const 72))
    (i64.load32_s (i32.const 80))
    (i64.load32_u (i32.const 80))
    (i64.load (i32.const 88))
    (i32.load16_s (i32.const 72)))

  ;; Overlapping memory.copy: forward (dst > src) and backward (dst < src)
  (func (export "overlap_mem_copy") (result i32 i32)
    ;; Initial bytes [0..8] = 1 2 3 4 5 6 7 8
    ;; Copy [0..4) -> [2..6): bytes [2..6) become 1 2 3 4 (must not clobber!)
    (memory.copy (i32.const 2) (i32.const 0) (i32.const 4))
    ;; Copy [2..6) -> [1..5): bytes [1..5) become 1 2 3 4
    (memory.copy (i32.const 1) (i32.const 2) (i32.const 4))
    (i32.load8_u (i32.const 1))
    (i32.load8_u (i32.const 4)))

  ;; local.tee, nop, drop, direct return_call (tail-recursive sum 1..n)
  (func $tail_sum (param $n i32) (param $acc i32) (result i32)
    (nop)
    (drop (i32.const 999))
    (if (result i32) (i32.eqz (local.get $n))
      (then (local.get $acc))
      (else
        (local.set $acc (i32.add (local.get $acc) (local.get $n)))
        (return_call $tail_sum
          (local.tee $n (i32.sub (local.get $n) (i32.const 1)))
          (local.get $acc)))))

  (func (export "sum_to") (param i32) (result i32)
    (return_call $tail_sum (local.get 0) (i32.const 0)))

  ;; externref + ref.is_null
  (func (export "ext_null") (result i32)
    (ref.is_null (ref.null extern)))

  ;; Imported table ops: table.size, overlapping table.copy, table.fill, table.grow max fail
  (func (export "table_ops") (result i32 i32 i32 i32 i32)
    (local $s0 i32)
    (local $gfail i32)
    (local $v1 i32)
    (local $v2 i32)
    (local $v3 i32)
    (local.set $s0 (table.size $t))
    ;; Overlapping forward copy: [0..2) -> [1..3): t[1]=f10, t[2]=f20
    (table.copy $t $t (i32.const 1) (i32.const 0) (i32.const 2))
    (local.set $v1 (call_indirect $t (result i32) (i32.const 1)))
    (local.set $v2 (call_indirect $t (result i32) (i32.const 2)))
    ;; table.fill [2..4) with $g1
    (table.fill $t (i32.const 2) (ref.func $g1) (i32.const 2))
    (local.set $v3 (call_indirect $t (result i32) (i32.const 3)))
    ;; table.grow beyond max (4 + 2 > 5) must return -1
    (local.set $gfail (table.grow $t (ref.null func) (i32.const 2)))
    (local.get $s0)
    (local.get $v1)
    (local.get $v2)
    (local.get $v3)
    (local.get $gfail))

  ;; OOB trap entrypoints
  (func (export "load_oob") (result i32) (i32.load (i32.const 65536)))
  (func (export "store_oob") (i32.store (i32.const 65534) (i32.const 1)))
  (func (export "mcopy_oob") (memory.copy (i32.const 65530) (i32.const 0) (i32.const 10)))
  (func (export "mfill_oob") (memory.fill (i32.const 65530) (i32.const 1) (i32.const 10)))
  (func (export "tset_oob") (table.set $t (i32.const 99) (ref.null func)))
  (func (export "tcopy_oob") (table.copy $t $t (i32.const 3) (i32.const 0) (i32.const 5)))
  (func (export "tinit_oob") (table.init $t $pelem (i32.const 3) (i32.const 0) (i32.const 2)))
  (func (export "tfill_oob") (table.fill $t (i32.const 3) (ref.null func) (i32.const 3)))
  (func (export "rcall_ind_oob") (result i32) (return_call_indirect $t (result i32) (i32.const 99)))
)

(assert_return (invoke "mem_widths")
  (i64.const -1)
  (i64.const 255)
  (i64.const -32767)
  (i64.const 32769)
  (i64.const -2147483646)
  (i64.const 2147483650)
  (i64.const 0x0102_0304_0506_0708)
  (i32.const -32767))
(assert_return (invoke "overlap_mem_copy") (i32.const 1) (i32.const 4))
(assert_return (invoke "sum_to" (i32.const 10)) (i32.const 55))
(assert_return (invoke "ext_null") (i32.const 1))
(assert_return (invoke "table_ops") (i32.const 4) (i32.const 10) (i32.const 20) (i32.const 100) (i32.const -1))

(assert_trap (invoke "load_oob") "out of bounds memory access")
(assert_trap (invoke "store_oob") "out of bounds memory access")
(assert_trap (invoke "mcopy_oob") "out of bounds memory access")
(assert_trap (invoke "mfill_oob") "out of bounds memory access")
(assert_trap (invoke "tset_oob") "out of bounds table access")
(assert_trap (invoke "tcopy_oob") "out of bounds table access")
(assert_trap (invoke "tinit_oob") "out of bounds table access")
(assert_trap (invoke "tfill_oob") "out of bounds table access")
(assert_trap (invoke "rcall_ind_oob") "undefined element")
