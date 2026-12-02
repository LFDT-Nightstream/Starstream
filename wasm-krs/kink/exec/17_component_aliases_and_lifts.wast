;; Component Model structural variants:
;; - numeric/anonymous `(alias outer 1 ...)`, `(alias core export ...)`, `(alias export ...)`
;; - `(func (type $ft) (canon lift ...))` (explicit type index lift)
;; - anonymous `(core func (canon lower ...))` with options
;; - named ascribed export `(export $id "name" (func ...) (func ...))`
;; - `(@custom ...)` annotation inside component

(component $root
  (@custom "starstream:meta" "v1")

  (type $ft (func (param "x" u32) (result u32)))

  (core module $m0
    (global (export "g") (mut i32) (i32.const 5))
    (table (export "t") 1 funcref)
    (memory (export "m") 1)
    (func (export "add_g") (param i32) (result i32)
      (i32.add (local.get 0) (global.get 0)))
  )

  ;; Nested component using anonymous aliases (numeric indices) & explicit `(type ...)` lift
  (component $c1
    (alias outer 1 0 (core module))
    (alias outer 1 0 (type))

    (core instance (instantiate 0))
    (alias core export 0 "g" (core global))
    (alias core export 0 "t" (core table))
    (alias core export 0 "m" (core memory))
    (alias core export 0 "add_g" (core func))

    ;; Explicit `(type 0)` lift (both named and unnamed)
    (func (type 0) (canon lift (core func 0)))
    (func $f_named (type 0) (canon lift (core func 0)))
    (export "add-anon" (func 0))
    (export $f_exp "add-named" (func $f_named) (func (param "x" u32) (result u32)))
  )

  ;; Nested component using anonymous `(alias outer 1 0 (component))` and anonymous `canon lower`
  (component $c2
    (alias outer 1 0 (component))
    (instance (instantiate 0))
    (alias export 0 "add-anon" (func))
    (alias export 0 "add-named" (func))

    (core module (memory (export "m") 1))
    (core instance (instantiate 0))
    (alias core export 0 "m" (core memory))

    ;; Anonymous `canon lower` with options
    (core func (canon lower (func 0) (memory 0)))
    (core func (canon lower (func 1)))
    (core instance
      (export "a" (func 0))
      (export "b" (func 1)))

    (core module
      (import "e" "a" (func $a (param i32) (result i32)))
      (import "e" "b" (func $b (param i32) (result i32)))
      (func (export "both") (param i32) (result i32)
        (i32.add (call $a (local.get 0)) (call $b (local.get 0))))
    )
    (core instance (instantiate 1 (with "e" (instance 1))))
    (alias core export 2 "both" (core func))
    (func (param "x" u32) (result u32) (canon lift (core func 2)))
    (export "both" (func 2))
  )

  (instance $i2 (instantiate $c2))
  (alias export $i2 "both" (func $out_both))
  (export "both" (func $out_both))
)

;; add_g(7) = 12; both(7) = 12 + 12 = 24
(assert_return (invoke "both" (u32.const 7)) (u32.const 24))

;; Anonymous resource type `(type (resource (rep i32)))` referenced by index 0
(component $anon_res
  (type (resource (rep i32)))
  (core func (canon resource.new 0))
  (core func (canon resource.rep 0))
  (core func (canon resource.drop 0))
  (core instance
    (export "new" (func 0))
    (export "rep" (func 1))
    (export "drop" (func 2)))
  (core module
    (import "ops" "new" (func $n (param i32) (result i32)))
    (import "ops" "rep" (func $r (param i32) (result i32)))
    (import "ops" "drop" (func $d (param i32)))
    (func (export "roundtrip") (param i32) (result i32)
      (local $h i32)
      (local $v i32)
      (local.set $h (call $n (local.get 0)))
      (local.set $v (call $r (local.get $h)))
      (call $d (local.get $h))
      (local.get $v)))
  (core instance (instantiate 0 (with "ops" (instance 0))))
  (alias core export 1 "roundtrip" (core func))
  (func (param "x" u32) (result u32) (canon lift (core func 3)))
  (export "roundtrip" (func 0))
)
(assert_return (invoke $anon_res "roundtrip" (u32.const 99)) (u32.const 99))
