(module $a (func (export "f") (result i32) i32.const 1))
(module (func (export "f") (result i32) i32.const 2))
(register "$a")
(assert_return (invoke $a "f") (i32.const 1))
(module
  (import "$a" "f" (func $f (result i32)))
  (func (export "call") (result i32) call $f))
(assert_return (invoke "call") (i32.const 2))
