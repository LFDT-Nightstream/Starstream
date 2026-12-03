;; Component Model Canonical ABI: primitives, char validation, record, tuple,
;; enum, flags, option, result, and variant (including i32<->i64 flat coercion).

(component
  (core module $m
    (memory (export "mem") 1)

    ;; echo_char(c: i32) -> i32
    (func (export "echo_char") (param i32) (result i32)
      (local.get 0))

    ;; make_bad_char() -> 0xD800 (invalid surrogate)
    (func (export "bad_char") (result i32)
      (i32.const 0xD800))

    ;; flip_enum(e: i32) -> (e + 1) % 3
    (func (export "next_color") (param i32) (result i32)
      (i32.rem_u (i32.add (local.get 0) (i32.const 1)) (i32.const 3)))

    ;; merge_flags(a: i32, b: i32) -> a | b
    (func (export "merge_flags") (param i32 i32) (result i32)
      (i32.or (local.get 0) (local.get 1)))

    ;; eval_variant(tag: i32, payload: i64) -> i64
    ;; variant { empty, small(u32), big(u64) } flattens to (i32, i64)!
    (func (export "eval_var") (param $tag i32) (param $pay i64) (result i64)
      (if (result i64) (i32.eqz (local.get $tag))
        (then (i64.const 0))
        (else
          (if (result i64) (i32.eq (local.get $tag) (i32.const 1))
            (then (i64.add (i64.and (local.get $pay) (i64.const 0xFFFFFFFF)) (i64.const 1000)))
            (else (i64.add (local.get $pay) (i64.const 1)))))))

    ;; safe_div(a: s32, b: s32) -> retptr holding result<s32, u8>
    ;; layout: byte 0 = disc (0=ok, 1=err), offset 4 = s32 payload OR byte 4 = u8 err
    (func (export "safe_div") (param $a i32) (param $b i32) (result i32)
      (local $ret i32)
      (local.set $ret (i32.const 64))
      (if (i32.eqz (local.get $b))
        (then
          (i32.store8 (local.get $ret) (i32.const 1))
          (i32.store8 (i32.add (local.get $ret) (i32.const 4)) (i32.const 7)))
        (else
          (i32.store8 (local.get $ret) (i32.const 0))
          (i32.store (i32.add (local.get $ret) (i32.const 4)) (i32.div_s (local.get $a) (local.get $b)))))
      (local.get $ret))

    ;; wrap_opt(tag: i32, v: i32) -> retptr holding option<u32>
    (func (export "inc_opt") (param $tag i32) (param $v i32) (result i32)
      (local $ret i32)
      (local.set $ret (i32.const 96))
      (if (i32.eqz (local.get $tag))
        (then (i32.store8 (local.get $ret) (i32.const 0)))
        (else
          (i32.store8 (local.get $ret) (i32.const 1))
          (i32.store (i32.add (local.get $ret) (i32.const 4)) (i32.add (local.get $v) (i32.const 1)))))
      (local.get $ret))

    ;; make_tuple(a: u16, b: s64) -> retptr holding tuple<s64, u16>
    ;; align=8, size=16: offset 0 = s64, offset 8 = u16
    (func (export "swap_tup") (param $a i32) (param $b i64) (result i32)
      (local $ret i32)
      (local.set $ret (i32.const 128))
      (i64.store (local.get $ret) (local.get $b))
      (i32.store16 (i32.add (local.get $ret) (i32.const 8)) (local.get $a))
      (local.get $ret))
  )

  (core instance $mi (instantiate $m))
  (alias core export $mi "mem" (core memory $mem))
  (alias core export $mi "echo_char" (core func $c_echo_char))
  (alias core export $mi "bad_char" (core func $c_bad_char))
  (alias core export $mi "next_color" (core func $c_next_color))
  (alias core export $mi "merge_flags" (core func $c_merge_flags))
  (alias core export $mi "eval_var" (core func $c_eval_var))
  (alias core export $mi "safe_div" (core func $c_safe_div))
  (alias core export $mi "inc_opt" (core func $c_inc_opt))
  (alias core export $mi "swap_tup" (core func $c_swap_tup))

  (type $color_def (enum "red" "green" "blue"))
  (export $color "color" (type $color_def))
  (type $perms_def (flags "read" "write" "exec"))
  (export $perms "perms" (type $perms_def))
  (type $num_var_def (variant (case "empty") (case "small" u32) (case "big" u64)))
  (export $num_var "num-var" (type $num_var_def))
  (type $div_res (result s32 (error u8)))
  (type $opt_u32 (option u32))
  (type $in_tup (tuple u16 s64))
  (type $out_tup (tuple s64 u16))

  (func $f_char (param "c" char) (result char) (canon lift (core func $c_echo_char)))
  (func $f_bad_char (result char) (canon lift (core func $c_bad_char)))
  (func $f_color (param "c" $color) (result $color) (canon lift (core func $c_next_color)))
  (func $f_flags (param "a" $perms) (param "b" $perms) (result $perms) (canon lift (core func $c_merge_flags)))
  (func $f_var (param "v" $num_var) (result u64) (canon lift (core func $c_eval_var)))
  (func $f_div (param "a" s32) (param "b" s32) (result $div_res) (canon lift (core func $c_safe_div) (memory $mem)))
  (func $f_opt (param "x" $opt_u32) (result $opt_u32) (canon lift (core func $c_inc_opt) (memory $mem)))
  (func $f_tup (param "t" $in_tup) (result $out_tup) (canon lift (core func $c_swap_tup) (memory $mem)))

  (export "echo-char" (func $f_char))
  (export "bad-char" (func $f_bad_char))
  (export "next-color" (func $f_color))
  (export "merge-flags" (func $f_flags))
  (export "eval-var" (func $f_var))
  (export "safe-div" (func $f_div))
  (export "inc-opt" (func $f_opt))
  (export "swap-tup" (func $f_tup))
)

(assert_return (invoke "echo-char" (char.const "A")) (char.const "A"))
(assert_return (invoke "next-color" (enum.const "green")) (enum.const "blue"))
(assert_return (invoke "next-color" (enum.const "blue")) (enum.const "red"))
(assert_return (invoke "merge-flags" (flags.const "read") (flags.const "exec")) (flags.const "read" "exec"))
(assert_return (invoke "eval-var" (variant.const "empty")) (u64.const 0))
(assert_return (invoke "eval-var" (variant.const "small" (u32.const 42))) (u64.const 1042))
(assert_return (invoke "eval-var" (variant.const "big" (u64.const 5000000000))) (u64.const 5000000001))
(assert_return (invoke "safe-div" (s32.const -20) (s32.const 4)) (result.ok (s32.const -5)))
(assert_return (invoke "safe-div" (s32.const 10) (s32.const 0)) (result.err (u8.const 7)))
(assert_return (invoke "inc-opt" (option.none)) (option.none))
(assert_return (invoke "inc-opt" (option.some (u32.const 41))) (option.some (u32.const 42)))
(assert_return (invoke "swap-tup" (tuple.const (u16.const 7) (s64.const -99))) (tuple.const (s64.const -99) (u16.const 7)))
;; Trap poisons the component instance (`may_enter = false`): re-entering must trap too.
(assert_trap (invoke "bad-char") "canonical ABI flat lift failed")
(assert_trap (invoke "echo-char" (char.const "A")) "cannot enter component instance")
