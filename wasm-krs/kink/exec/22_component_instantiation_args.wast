;; Component Model instantiation arguments (`BindSubCompArg` / `EnvAddExternItem`):
;; Passing `(core module ...)`, `(instance ...)`, and `(component ...)` via `(instantiate ... (with ...))`
;; in both named and unnamed import forms.

(component $linking_args
  ;; Core module to pass into sub-components
  (core module $adder_mod
    (func (export "add") (param i32 i32) (result i32)
      (i32.add (local.get 0) (local.get 1)))
  )

  ;; Leaf component exporting `inc(x) = x + 1`
  (component $inc_comp
    (core module $im
      (func (export "inc") (param i32) (result i32)
        (i32.add (local.get 0) (i32.const 1))))
    (core instance $ii (instantiate $im))
    (alias core export $ii "inc" (core func $ci))
    (func $fi (param "x" u32) (result u32) (canon lift (core func $ci)))
    (export "inc" (func $fi))
  )

  ;; Sub-component importing named `(core module $m ...)`, `(instance $i ...)`, and `(component $c ...)`
  (component $use_named
    (import "m" (core module $m
      (export "add" (func (param i32 i32) (result i32)))))
    (import "i" (instance $i
      (export "inc" (func (param "x" u32) (result u32)))))
    (import "c" (component $c
      (export "inc" (func (param "x" u32) (result u32)))))

    (core instance $mi (instantiate $m))
    (alias core export $mi "add" (core func $c_add))

    (alias export $i "inc" (func $i_inc))
    (instance $ci (instantiate $c))
    (alias export $ci "inc" (func $c_inc))

    (core func $l_i_inc (canon lower (func $i_inc)))
    (core func $l_c_inc (canon lower (func $c_inc)))
    (core instance $env
      (export "add" (func $c_add))
      (export "i_inc" (func $l_i_inc))
      (export "c_inc" (func $l_c_inc)))
    (core module $drv
      (import "env" "add" (func $add (param i32 i32) (result i32)))
      (import "env" "i_inc" (func $i_inc (param i32) (result i32)))
      (import "env" "c_inc" (func $c_inc (param i32) (result i32)))
      (func (export "compute") (param i32 i32) (result i32)
        (call $add (call $i_inc (local.get 0)) (call $c_inc (local.get 1)))))
    (core instance $di (instantiate $drv (with "env" (instance $env))))
    (alias core export $di "compute" (core func $cc))
    (func $fc (param "a" u32) (param "b" u32) (result u32) (canon lift (core func $cc)))
    (export "compute" (func $fc))
  )

  ;; Sub-component importing UNNAMED `(core module ...)`, `(instance ...)`, and `(component ...)`
  (component $use_anon
    (import "m" (core module
      (export "add" (func (param i32 i32) (result i32)))))
    (import "i" (instance
      (export "inc" (func (param "x" u32) (result u32)))))
    (import "c" (component
      (export "inc" (func (param "x" u32) (result u32)))))

    (core instance (instantiate 0))
    (alias core export 0 "add" (core func))

    (alias export 0 "inc" (func))
    (instance (instantiate 0))
    (alias export 1 "inc" (func))

    (core func (canon lower (func 0)))
    (core func (canon lower (func 1)))
    (core instance
      (export "add" (func 0))
      (export "i_inc" (func 1))
      (export "c_inc" (func 2)))
    (core module
      (import "env" "add" (func $add (param i32 i32) (result i32)))
      (import "env" "i_inc" (func $i_inc (param i32) (result i32)))
      (import "env" "c_inc" (func $c_inc (param i32) (result i32)))
      (func (export "compute") (param i32 i32) (result i32)
        (call $add (call $i_inc (local.get 0)) (call $c_inc (local.get 1)))))
    (core instance (instantiate 1 (with "env" (instance 1))))
    (alias core export 2 "compute" (core func))
    (func (param "a" u32) (param "b" u32) (result u32) (canon lift (core func 3)))
    (export "compute" (func 2))
  )

  ;; Empty nested component to pass as an instantiation argument (`eaei_ce`)
  (component $empty_comp)

  ;; Sub-component importing via named `(type ...)` references (`idi_cmt`, `idi_ft`, `idi_it`, `idi_ct`)
  ;; plus an empty component import (`eaei_ce`).
  (component $use_typed
    (core type $mt (module
      (export "add" (func (param i32 i32) (result i32)))))
    (type $ft (func (param "x" u32) (result u32)))
    (type $it (instance
      (export "inc" (func (param "x" u32) (result u32)))))
    (type $ct (component
      (export "inc" (func (param "x" u32) (result u32)))))

    (import "m" (core module $m (type $mt)))
    (import "f" (func $f (type $ft)))
    (import "i" (instance $i (type $it)))
    (import "c" (component $c (type $ct)))
    (import "e" (component $e))

    (instance $ei (instantiate $e))
    (core instance $mi (instantiate $m))
    (alias core export $mi "add" (core func $c_add))

    (alias export $i "inc" (func $i_inc))
    (instance $ci (instantiate $c))
    (alias export $ci "inc" (func $c_inc))

    (core func $l_f (canon lower (func $f)))
    (core func $l_i_inc (canon lower (func $i_inc)))
    (core func $l_c_inc (canon lower (func $c_inc)))
    (core instance $env
      (export "add" (func $c_add))
      (export "f" (func $l_f))
      (export "i_inc" (func $l_i_inc))
      (export "c_inc" (func $l_c_inc)))
    (core module $drv
      (import "env" "add" (func $add (param i32 i32) (result i32)))
      (import "env" "f" (func $f (param i32) (result i32)))
      (import "env" "i_inc" (func $i_inc (param i32) (result i32)))
      (import "env" "c_inc" (func $c_inc (param i32) (result i32)))
      (func (export "compute") (param i32 i32) (result i32)
        (call $add (call $f (call $i_inc (local.get 0))) (call $c_inc (local.get 1)))))
    (core instance $di (instantiate $drv (with "env" (instance $env))))
    (alias core export $di "compute" (core func $cc))
    (func $fc (param "a" u32) (param "b" u32) (result u32) (canon lift (core func $cc)))
    (export "compute" (func $fc))
  )

  (instance $inc_inst (instantiate $inc_comp))
  (alias export $inc_inst "inc" (func $inc_fn))

  (instance $named_inst (instantiate $use_named
    (with "m" (core module $adder_mod))
    (with "i" (instance $inc_inst))
    (with "c" (component $inc_comp))))

  (instance $anon_inst (instantiate $use_anon
    (with "m" (core module $adder_mod))
    (with "i" (instance $inc_inst))
    (with "c" (component $inc_comp))))

  (instance $typed_inst (instantiate $use_typed
    (with "m" (core module $adder_mod))
    (with "f" (func $inc_fn))
    (with "i" (instance $inc_inst))
    (with "c" (component $inc_comp))
    (with "e" (component $empty_comp))))

  (alias export $named_inst "compute" (func $f_named))
  (alias export $anon_inst "compute" (func $f_anon))
  (alias export $typed_inst "compute" (func $f_typed))
  (export "compute-named" (func $f_named))
  (export "compute-anon" (func $f_anon))
  (export "compute-typed" (func $f_typed))
)

;; (10 + 1) + (20 + 1) = 32
(assert_return (invoke $linking_args "compute-named" (u32.const 10) (u32.const 20)) (u32.const 32))
(assert_return (invoke $linking_args "compute-anon" (u32.const 10) (u32.const 20)) (u32.const 32))
;; ((10 + 1) + 1) + (20 + 1) = 33
(assert_return (invoke $linking_args "compute-typed" (u32.const 10) (u32.const 20)) (u32.const 33))
