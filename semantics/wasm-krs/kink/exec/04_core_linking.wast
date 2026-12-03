;; Core Wasm multi-module linking via `(register ...)`, shared memory,
;; mutable globals, and `(start ...)`.

(module $provider
  (memory (export "mem") 1)
  (global $counter (export "counter") (mut i32) (i32.const 0))

  (func $init
    (global.set $counter (i32.const 10))
    (i32.store (i32.const 0) (i32.const 100)))
  (start $init)

  (func (export "bump") (param i32) (result i32)
    (global.set $counter (i32.add (global.get $counter) (local.get 0)))
    (global.get $counter))
)

(register "prov" $provider)

(module $consumer
  (import "prov" "mem" (memory 1))
  (import "prov" "counter" (global $g (mut i32)))
  (import "prov" "bump" (func $bump (param i32) (result i32)))

  (func (export "run") (param i32) (result i32 i32)
    (local $v i32)
    (local.set $v (call $bump (local.get 0)))
    (i32.store (i32.const 0) (i32.add (i32.load (i32.const 0)) (local.get $v)))
    (global.get $g)
    (i32.load (i32.const 0)))
)

;; Start initialized counter=10, mem[0]=100.
;; run(5): bump(5)->15, mem[0]=115.
;; run(7): bump(7)->22, mem[0]=137.
(assert_return (invoke "run" (i32.const 5)) (i32.const 15) (i32.const 115))
(assert_return (invoke "run" (i32.const 7)) (i32.const 22) (i32.const 137))
(assert_return (invoke $provider "bump" (i32.const 20)) (i32.const 42))
