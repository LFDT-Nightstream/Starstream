(module
  (table 1 funcref)
  (func (drop (call_indirect (result i32) (i32.const 0))))
  (func (export "one") (type 1) (i32.const 42)))
(assert_return (invoke "one") (i32.const 42))

(module
  (func (block (result i32 i32) (i32.const 42) (i32.const 43)) drop drop)
  (func (export "two") (type 1) (i32.const 42) (i32.const 43)))
(assert_return (invoke "two") (i32.const 42) (i32.const 43))

;; Explicit and repeated inline signatures share a slot. A short block
;; does not introduce a function type. The nested linear call does.
(module
  (type (func (result i32)))
  (table 1 funcref)
  (func (local i32)
    block (result i64) i64.const 1 end drop
    i32.const 0 call_indirect (result i32) drop
    block
      i32.const 0 call_indirect (result i64) drop
    end)
  (func (export "third") (type 2) i64.const 77))
(assert_return (invoke "third") (i64.const 77))

;; Function arguments are expanded before their folded operator.
(module
  (table 1 funcref)
  (func (drop (call_indirect (result i64)
    (call_indirect (result i32) (i32.const 0)))))
  (func (export "inner") (type 1) i32.const 8)
  (func (export "outer") (type 2) i64.const 9))
(assert_return (invoke "inner") (i32.const 8))
(assert_return (invoke "outer") (i64.const 9))
