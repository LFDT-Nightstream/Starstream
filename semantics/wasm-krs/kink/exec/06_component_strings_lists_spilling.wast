;; Component Model Canonical ABI: UTF-8 strings, cabi_realloc, post-return,
;; lists of records, >16-param indirect spilling, and invalid UTF-8 trap.

(component
  (core module $m
    (memory (export "memory") 1)
    (global $heap (mut i32) (i32.const 1024))
    (global $post_calls (mut i32) (i32.const 0))

    (func (export "cabi_realloc") (param $op i32) (param $os i32) (param $align i32) (param $sz i32) (result i32)
      (local $ptr i32)
      (local $mask i32)
      (local.set $mask (i32.sub (local.get $align) (i32.const 1)))
      (local.set $ptr (i32.and (i32.add (global.get $heap) (local.get $mask)) (i32.xor (local.get $mask) (i32.const -1))))
      (global.set $heap (i32.add (local.get $ptr) (local.get $sz)))
      (local.get $ptr))

    (func (export "post_ret") (param $retptr i32)
      (global.set $post_calls (i32.add (global.get $post_calls) (i32.const 1))))

    (func (export "get_post_calls") (result i32)
      (global.get $post_calls))

    ;; Return a freshly allocated copy of input UTF-8 string
    (func (export "echo_str") (param $ptr i32) (param $len i32) (result i32)
      (local $out i32)
      (local $ret i32)
      (local.set $out (call 0 (i32.const 0) (i32.const 0) (i32.const 1) (local.get $len)))
      (memory.copy (local.get $out) (local.get $ptr) (local.get $len))
      (local.set $ret (i32.const 256))
      (i32.store (local.get $ret) (local.get $out))
      (i32.store (i32.add (local.get $ret) (i32.const 4)) (local.get $len))
      (local.get $ret))

    ;; Return invalid UTF-8 bytes (0xFF, 0xFE) -> must trap during lifting!
    (func (export "bad_utf8") (result i32)
      (local $ret i32)
      (i32.store8 (i32.const 400) (i32.const 0xFF))
      (i32.store8 (i32.const 401) (i32.const 0xFE))
      (local.set $ret (i32.const 300))
      (i32.store (local.get $ret) (i32.const 400))
      (i32.store (i32.add (local.get $ret) (i32.const 4)) (i32.const 2))
      (local.get $ret))

    ;; Sum weighted items: list<record { weight: u8, value: u32 }> (elem align=4, size=8)
    (func (export "weighted_sum") (param $ptr i32) (param $len i32) (result i32)
      (local $i i32)
      (local $acc i32)
      (local $base i32)
      (block $done
        (loop $lp
          (br_if $done (i32.ge_u (local.get $i) (local.get $len)))
          (local.set $base (i32.add (local.get $ptr) (i32.mul (local.get $i) (i32.const 8))))
          (local.set $acc
            (i32.add
              (local.get $acc)
              (i32.mul
                (i32.load8_u (local.get $base))
                (i32.load (i32.add (local.get $base) (i32.const 4))))))
          (local.set $i (i32.add (local.get $i) (i32.const 1)))
          (br $lp)))
      (local.get $acc))

    ;; 17 u32 params (> MAX_FLAT_PARAMS = 16) -> passed indirectly via single ptr!
    (func (export "sum17") (param $ptr i32) (result i32)
      (local $i i32)
      (local $acc i32)
      (block $done
        (loop $lp
          (br_if $done (i32.ge_u (local.get $i) (i32.const 17)))
          (local.set $acc (i32.add (local.get $acc) (i32.load (i32.add (local.get $ptr) (i32.mul (local.get $i) (i32.const 4))))))
          (local.set $i (i32.add (local.get $i) (i32.const 1)))
          (br $lp)))
      (local.get $acc))
  )

  (core instance $mi (instantiate $m))
  (alias core export $mi "memory" (core memory $mem))
  (alias core export $mi "cabi_realloc" (core func $realloc))
  (alias core export $mi "post_ret" (core func $post))
  (alias core export $mi "get_post_calls" (core func $get_post))
  (alias core export $mi "echo_str" (core func $c_echo))
  (alias core export $mi "bad_utf8" (core func $c_bad_utf8))
  (alias core export $mi "weighted_sum" (core func $c_wsum))
  (alias core export $mi "sum17" (core func $c_sum17))

  (type $item_def (record (field "weight" u8) (field "value" u32)))
  (export $item "item" (type $item_def))
  (type $items (list $item))

  (func $f_echo (param "s" string) (result string)
    (canon lift (core func $c_echo) (memory $mem) (realloc $realloc) (post-return $post) string-encoding=utf8))
  (func $f_bad_utf8 (result string)
    (canon lift (core func $c_bad_utf8) (memory $mem) string-encoding=utf8))
  (func $f_post_calls (result u32)
    (canon lift (core func $get_post)))
  (func $f_wsum (param "xs" $items) (result u32)
    (canon lift (core func $c_wsum) (memory $mem) (realloc $realloc)))
  (func $f_sum17
    (param "a0" u32) (param "a1" u32) (param "a2" u32) (param "a3" u32)
    (param "a4" u32) (param "a5" u32) (param "a6" u32) (param "a7" u32)
    (param "a8" u32) (param "a9" u32) (param "a10" u32) (param "a11" u32)
    (param "a12" u32) (param "a13" u32) (param "a14" u32) (param "a15" u32)
    (param "a16" u32)
    (result u32)
    (canon lift (core func $c_sum17) (memory $mem) (realloc $realloc)))

  (export "echo-str" (func $f_echo))
  (export "bad-utf8" (func $f_bad_utf8))
  (export "post-calls" (func $f_post_calls))
  (export "weighted-sum" (func $f_wsum))
  (export "sum17" (func $f_sum17))
)

(assert_return (invoke "echo-str" (str.const "hello \u{2605} starstream")) (str.const "hello \u{2605} starstream"))
(assert_return (invoke "post-calls") (u32.const 1))
(assert_return
  (invoke "weighted-sum"
    (list.const
      (record.const (field "weight" u8.const 2) (field "value" u32.const 10))
      (record.const (field "weight" u8.const 3) (field "value" u32.const 7))))
  (u32.const 41))
(assert_return
  (invoke "sum17"
    (u32.const 1) (u32.const 2) (u32.const 3) (u32.const 4)
    (u32.const 5) (u32.const 6) (u32.const 7) (u32.const 8)
    (u32.const 9) (u32.const 10) (u32.const 11) (u32.const 12)
    (u32.const 13) (u32.const 14) (u32.const 15) (u32.const 16)
    (u32.const 17))
  (u32.const 153))
;; Invalid UTF-8 traps and poisons the component instance.
(assert_trap (invoke "bad-utf8") "canonical ABI load failed")
(assert_trap (invoke "post-calls") "cannot enter component instance")
