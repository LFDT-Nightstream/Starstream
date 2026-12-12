;; Regression tests for upstream Core Wasm 2.0 & Component Model bugs fixed in Wave B1:
;; 1. Inline (memory (data ...)) / (memory (data)) and (table ... (elem ...)) segment indexing
;; 2. 0-arity (param), (result), (local) declarations
;; 3. (ref.extern N) and bare (ref.extern) script values & assert_return matchers
;; 4. Implicit lexical outer-scope lookup for nested components & types
;; 5. Component Model inline export & alias sugar forms (core/comp exports, inline core instance)

;; 1 & 2: inline data + explicit data $d, inline elem + explicit elem $e, empty (param)/(result)/(local)
(module
  (type $T (func (param) (result i32)))
  (memory (data "\AB"))
  (data $d "\CD")
  (table funcref (elem $f0))
  (elem $e func $f1)
  (func $f0 (type $T) (local) (i32.const 10))
  (func $f1 (type $T) (local) (i32.const 20))
  (func (export "init_and_load") (result i32)
    (memory.init $d (i32.const 0) (i32.const 0) (i32.const 1))
    (i32.load8_u (i32.const 0)))
  (func (export "table_init_call") (result i32)
    (table.init $e (i32.const 0) (i32.const 0) (i32.const 1))
    (call_indirect (type $T) (i32.const 0)))
)
(assert_return (invoke "init_and_load") (i32.const 0xCD))
(assert_return (invoke "table_init_call") (i32.const 20))

;; 1b: empty inline (memory (data)) still occupies data index 0
(module
  (memory (data))
  (data $d2 "\42")
  (func (export "grow_and_init") (result i32)
    (drop (memory.grow (i32.const 1)))
    (memory.init $d2 (i32.const 0) (i32.const 0) (i32.const 1))
    (i32.load8_u (i32.const 0)))
)
(assert_return (invoke "grow_and_init") (i32.const 0x42))

;; 3: (ref.extern N) and bare (ref.extern) in invoke & assert_return
(module $ext_mod
  (func (export "id") (param externref) (result externref) (local.get 0))
)
(assert_return (invoke $ext_mod "id" (ref.extern 42)) (ref.extern 42))
(assert_return (invoke $ext_mod "id" (ref.extern 7)) (ref.extern))
(assert_return (invoke $ext_mod "id" (ref.null extern)) (ref.null extern))

;; 4 & 5: implicit outer-scope lookup ($shared_ty, $c1) + inline export, inline core/comp aliases,
;; and inline anonymous core instance in `(with ... (instance ...))`
(component
  (type $shared_ty (record (field "x" u32)))
  (component $A
    (core module $m
      (global $cnt (mut i32) (i32.const 0))
      (func (export "inc") (global.set $cnt (i32.add (global.get $cnt) (i32.const 1))))
      (func (export "get") (result i32) (global.get $cnt))
      (func (export "bump") (param i32) (result i32) (i32.add (local.get 0) (i32.const 1)))
    )
    (core instance $i (instantiate $m))
    (export $r "r" (type $shared_ty))
    (func (export "inc") (canon lift (core func $i "inc")))
    (func (export "get") (result u32) (canon lift (core func $i "get")))
    (func (export "bump") (param "v" $r) (result $r) (canon lift (core func $i "bump")))
  )
  (component $B
    (import "inc" (func $inc))
    (component $c1
      (import "inc" (func $inc))
      (core func $inc_lower (canon lower (func $inc)))
      (core module $m (import "" "" (func $inc)) (start $inc))
      (core instance (instantiate $m (with "" (instance (export "" (func $inc_lower))))))
      (core instance (instantiate $m (with "" (instance (export "" (func $inc_lower))))))
    )
    (component $c2
      (import "inc" (func $inc))
      ;; `$c1` resolved via implicit outer-scope lookup into `$B`
      (instance (instantiate $c1 (with "inc" (func $inc))))
      (instance (instantiate $c1 (with "inc" (func $inc))))
    )
    (instance (instantiate $c2 (with "inc" (func $inc))))
  )
  (instance $a (instantiate $A))
  (instance $b (instantiate $B (with "inc" (func $a "inc"))))
  (export "get" (func $a "get"))
  (export "bump" (func $a "bump"))
)
(assert_return (invoke "get") (u32.const 4))
(assert_return (invoke "bump" (record.const (field "x" u32.const 41))) (record.const (field "x" u32.const 42)))
