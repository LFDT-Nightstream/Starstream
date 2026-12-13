;; Both pointers are aligned and their zero tag fits. Only the first reserves
;; all eight bytes of the inactive option payload and discriminant.
(component
  (core module $m
    (memory (export "m") 1)
    (func (export "f") (param i32) (result i32) (local.get 0)))
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "f" (core func $cf))
  (func (export "option-at") (param "ptr" u32) (result (option u32))
    (canon lift (core func $cf) (memory $mem))))
(assert_return (invoke "option-at" (u32.const 65528)) (option.none))
(assert_trap (invoke "option-at" (u32.const 65532)) "out of bounds")
