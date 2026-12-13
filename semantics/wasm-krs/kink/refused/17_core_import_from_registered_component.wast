;; Core module attempting to import a function from a registered component (`ritca_other`).

(component $c
  (core module $cm (func (export "f") (result i32) (i32.const 1)))
  (core instance $ci (instantiate $cm))
  (alias core export $ci "f" (core func $cf))
  (func $ff (result u32) (canon lift (core func $cf)))
  (export "f" (func $ff))
)
(register "c" $c)

(module
  (import "c" "f" (func $f (result i32)))
  (func (export "run") (result i32) (call $f))
)

(invoke "run")
