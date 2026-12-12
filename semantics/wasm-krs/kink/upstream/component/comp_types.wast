;; Auto-imported from types.wast by import-upstream-wast.ts
;; Filtered to wasm-krs fragment (22 forms, 19 assertions/invokes).

(component
  (core module $m (func (export "") (param i32) (result i32) local.get 0))
  (core instance $m (instantiate $m))
  (func (export "i-to-b") (param "a" u32) (result bool) (canon lift (core func $m "")))
  (func (export "i-to-u8") (param "a" u32) (result u8) (canon lift (core func $m "")))
  (func (export "i-to-s8") (param "a" u32) (result s8) (canon lift (core func $m "")))
  (func (export "i-to-u16") (param "a" u32) (result u16) (canon lift (core func $m "")))
  (func (export "i-to-s16") (param "a" u32) (result s16) (canon lift (core func $m "")))
  (func (export "b-to-i") (param "a" bool) (result u32) (canon lift (core func $m "")))
)

(assert_return (invoke "b-to-i" (bool.const false)) (u32.const 0))

(assert_return (invoke "b-to-i" (bool.const true)) (u32.const 1))

(assert_return (invoke "i-to-b" (u32.const 0)) (bool.const false))

(assert_return (invoke "i-to-b" (u32.const 1)) (bool.const true))

(assert_return (invoke "i-to-b" (u32.const 2)) (bool.const true))

(assert_return (invoke "i-to-u8" (u32.const 0x00)) (u8.const 0))

(assert_return (invoke "i-to-u8" (u32.const 0x01)) (u8.const 1))

(assert_return (invoke "i-to-u8" (u32.const 0xf01)) (u8.const 1))

(assert_return (invoke "i-to-u8" (u32.const 0xf00)) (u8.const 0))

(assert_return (invoke "i-to-s8" (u32.const 0xffffffff)) (s8.const -1))

(assert_return (invoke "i-to-s8" (u32.const 127)) (s8.const 127))

(assert_return (invoke "i-to-u16" (u32.const 0)) (u16.const 0))

(assert_return (invoke "i-to-u16" (u32.const 1)) (u16.const 1))

(assert_return (invoke "i-to-u16" (u32.const 0xffffffff)) (u16.const 0xffff))

(assert_return (invoke "i-to-s16" (u32.const 0)) (s16.const 0))

(assert_return (invoke "i-to-s16" (u32.const 1)) (s16.const 1))

(assert_return (invoke "i-to-s16" (u32.const 0xffffffff)) (s16.const -1))

(component
  (core module $m
    (memory (export "memory") 1)
    (global $last (mut i32) (i32.const 8))
    (func $realloc (export "realloc") (param i32 i32 i32 i32) (result i32)
      (local $ret i32)
      (local.set $ret
        (i32.and
          (i32.add (global.get $last) (i32.sub (local.get 2) (i32.const 1)))
          (i32.sub (i32.const 0) (local.get 2))))
      (global.set $last (i32.add (local.get $ret) (local.get 3)))
      (local.get $ret))

    ;; Each element is 16 bytes: the option discriminant at 0, its payload at
    ;; 1, the result discriminant at 4, and the error string's pointer and
    ;; length at 8 and 12.
    (func (export "take") (param $ptr i32) (param $len i32) (result i32)
      (local $ret i32)
      (if (i32.ne (local.get $len) (i32.const 3)) (then unreachable))

      ;; (option.none) (result.ok)
      (if (i32.ne (i32.load8_u offset=0 (local.get $ptr)) (i32.const 0)) (then unreachable))
      (if (i32.ne (i32.load8_u offset=4 (local.get $ptr)) (i32.const 0)) (then unreachable))

      ;; (option.some 2) (result.err "hello there")
      (if (i32.ne (i32.load8_u offset=16 (local.get $ptr)) (i32.const 1)) (then unreachable))
      (if (i32.ne (i32.load8_u offset=17 (local.get $ptr)) (i32.const 2)) (then unreachable))
      (if (i32.ne (i32.load8_u offset=20 (local.get $ptr)) (i32.const 1)) (then unreachable))
      (if (i32.ne (i32.load offset=28 (local.get $ptr)) (i32.const 11)) (then unreachable))
      (if (i32.ne (i32.load8_u (i32.load offset=24 (local.get $ptr))) (i32.const 0x68))
        (then unreachable))

      ;; (option.some 200) (result.err "general kenobi")
      (if (i32.ne (i32.load8_u offset=32 (local.get $ptr)) (i32.const 1)) (then unreachable))
      (if (i32.ne (i32.load8_u offset=33 (local.get $ptr)) (i32.const 200)) (then unreachable))
      (if (i32.ne (i32.load8_u offset=36 (local.get $ptr)) (i32.const 1)) (then unreachable))
      (if (i32.ne (i32.load offset=44 (local.get $ptr)) (i32.const 14)) (then unreachable))
      (if (i32.ne (i32.load8_u (i32.load offset=40 (local.get $ptr))) (i32.const 0x67))
        (then unreachable))

      ;; Return the same list back to the caller.
      (local.set $ret (call $realloc (i32.const 0) (i32.const 0) (i32.const 4) (i32.const 8)))
      (i32.store offset=0 (local.get $ret) (local.get $ptr))
      (i32.store offset=4 (local.get $ret) (local.get $len))
      (local.get $ret))
  )
  (core instance $i (instantiate $m))

  (type $a (option u8))
  (type $b (result (error string)))
  (type $input (list (tuple $a $b)))
  (func (export "take") (param "a" $input) (result $input)
    (canon lift (core func $i "take") (memory (core memory $i "memory"))
      (realloc (core func $i "realloc"))))
)

(assert_return
  (invoke "take" (list.const
    (tuple.const (option.none) (result.ok))
    (tuple.const (option.some (u8.const 2)) (result.err (str.const "hello there")))
    (tuple.const (option.some (u8.const 200)) (result.err (str.const "general kenobi")))))
  (list.const
    (tuple.const (option.none) (result.ok))
    (tuple.const (option.some (u8.const 2)) (result.err (str.const "hello there")))
    (tuple.const (option.some (u8.const 200)) (result.err (str.const "general kenobi")))))

(component
  (core module $m
    (memory (export "memory") 1)
    (global $last (mut i32) (i32.const 8))
    (func $realloc (export "realloc") (param i32 i32 i32 i32) (result i32)
      (local $ret i32)
      (local.set $ret
        (i32.and
          (i32.add (global.get $last) (i32.sub (local.get 2) (i32.const 1)))
          (i32.sub (i32.const 0) (local.get 2))))
      (global.set $last (i32.add (local.get $ret) (local.get 3)))
      (local.get $ret))
    (func (export "echo") (param i32 i32) (result i32)
      (local $base i32)
      (local.set $base
        (call $realloc (i32.const 0) (i32.const 0) (i32.const 4) (i32.const 8)))
      (i32.store offset=0 (local.get $base) (local.get 0))
      (i32.store offset=4 (local.get $base) (local.get 1))
      (local.get $base))
  )
  (core instance $i (instantiate $m))
  (func (export "echo") (param "a" string) (result string)
    (canon lift (core func $i "echo") (memory (core memory $i "memory"))
      (realloc (core func $i "realloc"))))
)

(assert_return (invoke "echo" (str.const "hello, component!"))
  (str.const "hello, component!"))
