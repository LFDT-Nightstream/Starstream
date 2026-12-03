;; Upstream Core Wasm spec edge cases:
;; - top-level `br 0` exiting function frame (`br-hit-frame`)
;; - backward overlapping `table.copy` (`dst < src`) & `n = 0` no-op
;; - default-initialized `funcref` / `externref` locals & null ref returns
;; - explicit `+` signed integer literals & full WAT string escape sequences
;; - unnamed `(register "...")`, 0-result `(assert_return ...)`, 0-arg named `(invoke $id "...")`

(module $helper
  (func (export "ping") (result i32) (i32.const +42))
)
(register "helper")

(module
  (import "helper" "ping" (func $ping (result i32)))
  (memory 1)
  ;; Exercise every WAT string escape: \t \n \r \" \' \\ \xx \u{00E9} \u{1F600}
  (data (i32.const 0) "\t\n\r\"\'\\\7f\u{00e9}\u{1f600}")

  (table $t 4 funcref)
  (func $f1 (result i32) (i32.const 11))
  (func $f2 (result i32) (i32.const 22))
  (func $f3 (result i32) (i32.const 33))
  (elem (i32.const 0) $f1 $f2 $f3)

  ;; Top-level `br 0` exits the function frame directly with value 77
  (func (export "br_frame") (result i32)
    (i32.const 77)
    (br 0)
    (i32.const 99))

  ;; Void function for 0-result `(assert_return (invoke "noop"))`
  (func (export "noop") (nop))

  ;; Backward overlapping table.copy (`dst < src`) and `n = 0` no-op
  (func (export "table_copy_back") (result i32 i32 i32)
    ;; Initial: [f1, f2, f3, null]
    ;; Copy [1..3) -> [0..2): must become [f2, f3, f3, null]
    (table.copy $t $t (i32.const 0) (i32.const 1) (i32.const 2))
    ;; Zero-length copy at end of table is a valid no-op
    (table.copy $t $t (i32.const 4) (i32.const 4) (i32.const 0))
    (call_indirect $t (result i32) (i32.const 0))
    (call_indirect $t (result i32) (i32.const 1))
    (call_indirect $t (result i32) (i32.const 2)))

  ;; Default-initialized funcref & externref locals must be null
  (func (export "default_refs") (result funcref externref)
    (local $f funcref)
    (local $e externref)
    (local.get $f)
    (local.get $e))

  ;; Verify decoded WAT data escapes: byte 0=\t(9), byte 1=\n(10), byte 2=\r(13),
  ;; byte 3=\"(34), byte 4=\'(39), byte 5=\\(92), byte 6=\7f(127),
  ;; bytes 7..8=\u{00e9}(0xC3 0xA9), bytes 9..12=\u{1f600}(0xF0 0x9F 0x98 0x80)
  (func (export "check_escapes") (result i32 i32 i32 i32 i32)
    (i32.add (i32.load8_u (i32.const 0)) (i32.load8_u (i32.const 1)))
    (i32.add (i32.load8_u (i32.const 2)) (i32.load8_u (i32.const 3)))
    (i32.add (i32.load8_u (i32.const 4)) (i32.load8_u (i32.const 5)))
    (i32.add (i32.load8_u (i32.const 6)) (i32.load8_u (i32.const 7)))
    (i32.add (i32.load8_u (i32.const 9)) (i32.load8_u (i32.const 12))))

  (func (export "call_helper") (result i32)
    (call $ping))
)

(assert_return (invoke $helper "ping") (i32.const 42))
(assert_return (invoke "call_helper") (i32.const 42))
(assert_return (invoke "br_frame") (i32.const 77))
(assert_return (invoke "noop"))
(assert_return (invoke "table_copy_back") (i32.const 22) (i32.const 33) (i32.const 33))
(assert_return (invoke "default_refs") (ref.null func) (ref.null extern))
;; 9+10=19, 13+34=47, 39+92=131, 127+195=322, 240+128=368
(assert_return (invoke "check_escapes") (i32.const 19) (i32.const 47) (i32.const 131) (i32.const 322) (i32.const 368))
