;; Auto-imported from func_ptrs.wast by import-upstream-wast.ts
;; Filtered to wasm-krs fragment (24 forms, 22 assertions/invokes).

(module
  (type $T (func (param) (result i32)))
  (type $U (func (param) (result i32)))
  (table funcref (elem $t1 $t2 $t3 $u1 $u2 $t1 $t3))

  (func $t1 (type $T) (i32.const 1))
  (func $t2 (type $T) (i32.const 2))
  (func $t3 (type $T) (i32.const 3))
  (func $u1 (type $U) (i32.const 4))
  (func $u2 (type $U) (i32.const 5))

  (func (export "callt") (param $i i32) (result i32)
    (call_indirect (type $T) (local.get $i))
  )

  (func (export "callu") (param $i i32) (result i32)
    (call_indirect (type $U) (local.get $i))
  )
)

(assert_return (invoke "callt" (i32.const 0)) (i32.const 1))

(assert_return (invoke "callt" (i32.const 1)) (i32.const 2))

(assert_return (invoke "callt" (i32.const 2)) (i32.const 3))

(assert_return (invoke "callt" (i32.const 3)) (i32.const 4))

(assert_return (invoke "callt" (i32.const 4)) (i32.const 5))

(assert_return (invoke "callt" (i32.const 5)) (i32.const 1))

(assert_return (invoke "callt" (i32.const 6)) (i32.const 3))

(assert_trap (invoke "callt" (i32.const 7)) "undefined element")

(assert_trap (invoke "callt" (i32.const 100)) "undefined element")

(assert_trap (invoke "callt" (i32.const -1)) "undefined element")

(assert_return (invoke "callu" (i32.const 0)) (i32.const 1))

(assert_return (invoke "callu" (i32.const 1)) (i32.const 2))

(assert_return (invoke "callu" (i32.const 2)) (i32.const 3))

(assert_return (invoke "callu" (i32.const 3)) (i32.const 4))

(assert_return (invoke "callu" (i32.const 4)) (i32.const 5))

(assert_return (invoke "callu" (i32.const 5)) (i32.const 1))

(assert_return (invoke "callu" (i32.const 6)) (i32.const 3))

(assert_trap (invoke "callu" (i32.const 7)) "undefined element")

(assert_trap (invoke "callu" (i32.const 100)) "undefined element")

(assert_trap (invoke "callu" (i32.const -1)) "undefined element")

(module
  (type $T (func (result i32)))
  (table funcref (elem 0 1))

  (func $t1 (type $T) (i32.const 1))
  (func $t2 (type $T) (i32.const 2))

  (func (export "callt") (param $i i32) (result i32)
    (call_indirect (type $T) (local.get $i))
  )
)

(assert_return (invoke "callt" (i32.const 0)) (i32.const 1))

(assert_return (invoke "callt" (i32.const 1)) (i32.const 2))
