;; A lowered option.none still requires the entire eight-byte return area.
(component
  (component $callee
    (core module $impl
      (memory (export "m") 1)
      (func (export "none") (result i32) (i32.const 0)))
    (core instance $i (instantiate $impl))
    (alias core export $i "m" (core memory $mem))
    (alias core export $i "none" (core func $none))
    (func (export "none") (result (option u32)) (canon lift (core func $none) (memory $mem))))
  (instance $i (instantiate $callee))
  (alias export $i "none" (func $none))
  (core module $memory (memory (export "m") 1))
  (core instance $mi (instantiate $memory))
  (alias core export $mi "m" (core memory $mem))
  (core func $write (canon lower (func $none) (memory $mem)))
  (core instance $env (export "write" (func $write)))
  (core module $driver
    (import "env" "write" (func $write (param i32)))
    (func (export "write") (param i32) (call $write (local.get 0))))
  (core instance $di (instantiate $driver (with "env" (instance $env))))
  (alias core export $di "write" (core func $w))
  (func (export "write") (param "ptr" u32) (canon lift (core func $w))))
(assert_return (invoke "write" (u32.const 65528)))
(assert_trap (invoke "write" (u32.const 65532)) "out of bounds")
