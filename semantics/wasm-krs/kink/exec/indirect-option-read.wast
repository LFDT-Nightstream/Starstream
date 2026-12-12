;; Fifteen u32 values and an option u32 occupy 68 bytes. Both pointers
;; fit the zero tag. Only the first fits the inactive payload too.
(component
  (component $callee
    (core module $impl
      (memory (export "m") 1)
      (func (export "alloc") (param i32 i32 i32 i32) (result i32) (i32.const 256))
      (func (export "accept") (param i32) (result i32) (i32.const 42)))
    (core instance $i (instantiate $impl))
    (alias core export $i "m" (core memory $mem))
    (alias core export $i "alloc" (core func $alloc))
    (alias core export $i "accept" (core func $accept))
    (func (export "accept")
      (param "a0" u32) (param "a1" u32) (param "a2" u32) (param "a3" u32)
      (param "a4" u32) (param "a5" u32) (param "a6" u32) (param "a7" u32)
      (param "a8" u32) (param "a9" u32) (param "a10" u32) (param "a11" u32)
      (param "a12" u32) (param "a13" u32) (param "a14" u32)
      (param "last" (option u32)) (result u32)
      (canon lift (core func $accept) (memory $mem) (realloc $alloc))))
  (instance $i (instantiate $callee))
  (alias export $i "accept" (func $accept))
  (core module $memory (memory (export "m") 1))
  (core instance $mi (instantiate $memory))
  (alias core export $mi "m" (core memory $mem))
  (core func $read (canon lower (func $accept) (memory $mem)))
  (core instance $env (export "read" (func $read)))
  (core module $driver
    (import "env" "read" (func $read (param i32) (result i32)))
    (func (export "read") (param i32) (result i32) (call $read (local.get 0))))
  (core instance $di (instantiate $driver (with "env" (instance $env))))
  (alias core export $di "read" (core func $r))
  (func (export "read") (param "ptr" u32) (result u32) (canon lift (core func $r))))
(assert_return (invoke "read" (u32.const 65468)) (u32.const 42))
(assert_trap (invoke "read" (u32.const 65472)) "out of bounds")
