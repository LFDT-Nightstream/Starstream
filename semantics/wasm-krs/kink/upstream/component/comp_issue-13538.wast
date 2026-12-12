;; Auto-imported from issue-13538.wast by import-upstream-wast.ts
;; Filtered to wasm-krs fragment (4 forms, 2 assertions/invokes).

(component
  (core module $M
    (memory (export "mem") 1)
    (func (export "writeit") (param i32 i32)
      (i32.store (local.get 0) (local.get 1))))
  (core instance $m (instantiate $M))
  (core module $N
    (import "" "mem" (memory 1))
    (import "" "writeit" (func $writeit (param i32 i32)))
    (func (export "g") (result i32)
      (i32.load (i32.const 0))
      drop
      (call $writeit (i32.const 0) (i32.const 123))
      (i32.load (i32.const 0))))
  (core instance $n (instantiate $N
    (with "" (instance
      (export "mem" (memory $m "mem"))
      (export "writeit" (func $m "writeit"))))))
  (func (export "g") (result u32) (canon lift (core func $n "g"))))

(assert_return (invoke "g") (u32.const 123))

(component
  (core module $M
    (global (export "glob") (mut i32) (i32.const 0))
    (func (export "writeit") (param i32)
      (global.set 0 (local.get 0))))
  (core instance $m (instantiate $M))
  (core module $N
    (import "" "glob" (global $glob (mut i32)))
    (import "" "writeit" (func $writeit (param i32)))
    (func (export "g") (result i32)
      (global.get $glob)
      drop
      (call $writeit (i32.const 123))
      (global.get $glob)))
  (core instance $n (instantiate $N
    (with "" (instance
      (export "glob" (global $m "glob"))
      (export "writeit" (func $m "writeit"))))))
  (func (export "g") (result u32) (canon lift (core func $n "g"))))

(assert_return (invoke "g") (u32.const 123))
