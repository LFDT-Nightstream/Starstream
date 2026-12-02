;; Core Wasm structured control, multi-value blocks/loops, br_table,
;; call_indirect, and return_call / return_call_indirect tail calls.

(module
  (type $unary (func (param i32) (result i32)))
  (type $binary (func (param i32 i32) (result i32)))

  (table 3 funcref)
  (elem (i32.const 0) $inc $dbl)

  (func $inc (type $unary)
    (i32.add (local.get 0) (i32.const 1)))

  (func $dbl (type $unary)
    (i32.mul (local.get 0) (i32.const 2)))

  ;; Multi-value block + br carrying 2 values
  (func (export "mv_block") (param $cond i32) (result i32 i32)
    (i32.const 10)
    (i32.const 20)
    (block $b (param i32 i32) (result i32 i32)
      (if (local.get $cond)
        (then
          (i32.const 100)
          (i32.const 200)
          (br $b)))
      (i32.add)
      (i32.const 99)))

  ;; Multi-value loop computing Fibonacci (a, b, n) -> a
  (func (export "fib") (param $n i32) (result i32)
    (local $a i32)
    (local $b i32)
    (local $tmp i32)
    (local.set $a (i32.const 0))
    (local.set $b (i32.const 1))
    (block $exit
      (loop $step
        (br_if $exit (i32.eqz (local.get $n)))
        (local.set $tmp (i32.add (local.get $a) (local.get $b)))
        (local.set $a (local.get $b))
        (local.set $b (local.get $tmp))
        (local.set $n (i32.sub (local.get $n) (i32.const 1)))
        (br $step)))
    (local.get $a))

  ;; br_table switch
  (func (export "switch") (param $x i32) (result i32)
    (block $d
      (block $c2
        (block $c1
          (block $c0
            (br_table $c0 $c1 $c2 $d (local.get $x)))
          (return (i32.const 10)))
        (return (i32.const 20)))
      (return (i32.const 30)))
    (i32.const 99))

  ;; Typed select
  (func (export "pick") (param i32 i32 i32) (result i32)
    (select (result i32) (local.get 0) (local.get 1) (local.get 2)))

  ;; call_indirect & return_call_indirect
  (func (export "apply") (param $idx i32) (param $x i32) (result i32)
    (call_indirect (type $unary) (local.get $x) (local.get $idx)))

  (func (export "tail_apply") (param $idx i32) (param $x i32) (result i32)
    (return_call_indirect (type $unary) (local.get $x) (local.get $idx)))

  (func (export "bad_type") (param $idx i32) (result i32)
    (call_indirect (type $binary) (i32.const 1) (i32.const 2) (local.get $idx)))

  (func (export "boom")
    (unreachable))
)

(assert_return (invoke "mv_block" (i32.const 1)) (i32.const 100) (i32.const 200))
(assert_return (invoke "mv_block" (i32.const 0)) (i32.const 30) (i32.const 99))
(assert_return (invoke "fib" (i32.const 10)) (i32.const 55))
(assert_return (invoke "switch" (i32.const 0)) (i32.const 10))
(assert_return (invoke "switch" (i32.const 1)) (i32.const 20))
(assert_return (invoke "switch" (i32.const 2)) (i32.const 30))
(assert_return (invoke "switch" (i32.const 7)) (i32.const 99))
(assert_return (invoke "pick" (i32.const 11) (i32.const 22) (i32.const 1)) (i32.const 11))
(assert_return (invoke "pick" (i32.const 11) (i32.const 22) (i32.const 0)) (i32.const 22))
(assert_return (invoke "apply" (i32.const 0) (i32.const 41)) (i32.const 42))
(assert_return (invoke "tail_apply" (i32.const 1) (i32.const 21)) (i32.const 42))

(assert_trap (invoke "apply" (i32.const 2) (i32.const 0)) "uninitialized element")
(assert_trap (invoke "apply" (i32.const 9) (i32.const 0)) "undefined element")
(assert_trap (invoke "bad_type" (i32.const 0)) "indirect call type mismatch")
(assert_trap (invoke "boom") "unreachable")
