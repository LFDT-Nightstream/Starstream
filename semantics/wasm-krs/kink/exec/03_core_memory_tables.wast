;; Core Wasm linear memory, bulk memory, reference types, and table ops.

(module
  (memory 1 2)
  (data $passive "\10\20\30\40\80\FF")

  (table $t 2 4 funcref)
  (elem $pe func $f1 $f2)
  (elem declare func $f1 $f2)

  (func $f1 (result i32) (i32.const 111))
  (func $f2 (result i32) (i32.const 222))

  (func (export "test_mem_ops") (result i32 i32 i32)
    ;; Initialize 6 bytes at offset 16 from passive data segment
    (memory.init $passive (i32.const 16) (i32.const 0) (i32.const 6))
    (data.drop $passive)
    ;; Fill 4 bytes at offset 32 with 0xAB
    (memory.fill (i32.const 32) (i32.const 0xAB) (i32.const 4))
    ;; Store i64 and read back via i32.load16_s + i32.load8_u + i64.load32_s
    (i64.store offset=64 (i32.const 0) (i64.const 0x11223344_800000FF))
    ;; Return: load8_s(20) = -128, load8_u(35) = 0xAB (171), load16_u(64) = 0x00FF (255)
    (i32.load8_s (i32.const 20))
    (i32.load8_u (i32.const 35))
    (i32.load16_u offset=64 (i32.const 0)))

  (func (export "test_mem_grow") (result i32 i32 i32)
    (local $old i32)
    (local $fail i32)
    (local.set $old (memory.grow (i32.const 1)))
    (local.set $fail (memory.grow (i32.const 1)))
    (local.get $old)
    (local.get $fail)
    (memory.size))

  (func (export "test_table_ops") (result i32 i32 i32)
    (local $old_sz i32)
    ;; Init table[0..2] from passive elem segment
    (table.init $t $pe (i32.const 0) (i32.const 0) (i32.const 2))
    (elem.drop $pe)
    ;; Grow table by 2 with null funcrefs
    (local.set $old_sz (table.grow $t (ref.null func) (i32.const 2)))
    ;; Copy table[0..2] -> table[2..4]
    (table.copy $t $t (i32.const 2) (i32.const 0) (i32.const 2))
    ;; Set table[0] = ref.func $f2
    (table.set $t (i32.const 0) (ref.func $f2))
    ;; Return old_sz (2), is_null(table.get 0) (0), call_indirect(2) + call_indirect(0) (111 + 222 = 333)
    (local.get $old_sz)
    (ref.is_null (table.get $t (i32.const 0)))
    (i32.add
      (call_indirect $t (result i32) (i32.const 2))
      (call_indirect $t (result i32) (i32.const 0))))

  (func (export "oob_mem_init")
    ;; $passive was already dropped, so non-zero len traps!
    (memory.init $passive (i32.const 0) (i32.const 0) (i32.const 1)))

  (func (export "oob_table") (result i32)
    (ref.is_null (table.get $t (i32.const 99))))
)

(assert_return (invoke "test_mem_ops") (i32.const -128) (i32.const 171) (i32.const 255))
(assert_return (invoke "test_mem_grow") (i32.const 1) (i32.const -1) (i32.const 2))
(assert_return (invoke "test_table_ops") (i32.const 2) (i32.const 0) (i32.const 333))
(assert_trap (invoke "oob_mem_init") "out of bounds memory access")
(assert_trap (invoke "oob_table") "out of bounds table access")
