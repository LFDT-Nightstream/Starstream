;; Upstream Component Model Canonical ABI edge cases:
;; - UTF-8 multi-byte boundaries (2/3/4-byte valid scalars + overlong / surrogate / >U+10FFFF / truncated traps)
;; - multi-size `flags` (1 -> u8, 12 -> u16, 20 -> u32, 32 -> max valid u32 flags!)
;; - empty `list.const` and `flags.const`
;; - cross-component flat-param `canon lower` -> `canon lift` for `list`, `option`,
;;   `result`, and `variant` (exercising `i64 <-> i32` flat coercion!)

(component $abi_edges
  ;; Multi-size flag types (Component Model MVP allows 1..=32 labels)
  (type $f1_def (flags "a0"))
  (export $f1 "f1" (type $f1_def))
  (type $f12_def (flags "b0" "b1" "b2" "b3" "b4" "b5" "b6" "b7" "b8" "b9" "b10" "b11"))
  (export $f12 "f12" (type $f12_def))
  (type $f20_def (flags "c0" "c1" "c2" "c3" "c4" "c5" "c6" "c7" "c8" "c9" "c10" "c11" "c12" "c13" "c14" "c15" "c16" "c17" "c18" "c19"))
  (export $f20 "f20" (type $f20_def))
  (type $f32_def (flags
    "d0" "d1" "d2" "d3" "d4" "d5" "d6" "d7" "d8" "d9" "d10" "d11" "d12" "d13" "d14" "d15"
    "d16" "d17" "d18" "d19" "d20" "d21" "d22" "d23" "d24" "d25" "d26" "d27" "d28" "d29" "d30" "d31"))
  (export $f32 "f32" (type $f32_def))
  ;; Record combining u8, u16, u32 flags to exercise memory alignment & byte sizes
  (type $frec_def (record (field "a" $f1) (field "b" $f12) (field "c" $f20)))
  (export $frec "frec" (type $frec_def))

  (type $v_coerce_def (variant (case "empty") (case "small" u32) (case "big" u64)))
  (export $v_coerce "v-coerce" (type $v_coerce_def))

  (core module $m
    (memory (export "memory") 1)
    (global $heap (mut i32) (i32.const 2048))

    (func (export "cabi_realloc") (param $op i32) (param $os i32) (param $align i32) (param $sz i32) (result i32)
      (local $ptr i32)
      (local $mask i32)
      (local.set $mask (i32.sub (local.get $align) (i32.const 1)))
      (local.set $ptr (i32.and (i32.add (global.get $heap) (local.get $mask)) (i32.xor (local.get $mask) (i32.const -1))))
      (global.set $heap (i32.add (local.get $ptr) (local.get $sz)))
      (local.get $ptr))

    ;; 1-, 12-, 20-, and 32-flag types all flatten to 1 i32 (and test memory layout via record!)
    (func (export "id_f1") (param i32) (result i32) (local.get 0))
    (func (export "id_f12") (param i32) (result i32) (local.get 0))
    (func (export "id_f20") (param i32) (result i32) (local.get 0))
    (func (export "id_f32") (param i32) (result i32) (local.get 0))
    ;; Record { a: f1 (u8 @0), b: f12 (u16 @2), c: f20 (u32 @4) } -> 8-byte retptr
    (func (export "id_frec") (param $a i32) (param $b i32) (param $c i32) (result i32)
      (i32.store8 (i32.const 64) (local.get $a))
      (i32.store16 (i32.const 66) (local.get $b))
      (i32.store (i32.const 68) (local.get $c))
      (i32.const 64))

    ;; Echo UTF-8 string & char (testing 2/3/4-byte UTF-8 scalars)
    (func (export "echo_str") (param $p i32) (param $l i32) (result i32)
      (i32.store (i32.const 96) (local.get $p))
      (i32.store (i32.const 100) (local.get $l))
      (i32.const 96))
    (func (export "echo_char") (param i32) (result i32) (local.get 0))
  )

  (core instance $mi (instantiate $m))
  (alias core export $mi "memory" (core memory $mem))
  (alias core export $mi "cabi_realloc" (core func $realloc))
  (alias core export $mi "id_f1" (core func $c_f1))
  (alias core export $mi "id_f12" (core func $c_f12))
  (alias core export $mi "id_f20" (core func $c_f20))
  (alias core export $mi "id_f32" (core func $c_f32))
  (alias core export $mi "id_frec" (core func $c_frec))
  (alias core export $mi "echo_str" (core func $c_str))
  (alias core export $mi "echo_char" (core func $c_chr))

  (func $f_f1 (param "x" $f1) (result $f1) (canon lift (core func $c_f1)))
  (func $f_f12 (param "x" $f12) (result $f12) (canon lift (core func $c_f12)))
  (func $f_f20 (param "x" $f20) (result $f20) (canon lift (core func $c_f20)))
  (func $f_f32 (param "x" $f32) (result $f32) (canon lift (core func $c_f32)))
  (func $f_frec (param "x" $frec) (result $frec) (canon lift (core func $c_frec) (memory $mem)))
  (func $f_str (param "s" string) (result string) (canon lift (core func $c_str) (memory $mem) (realloc $realloc) string-encoding=utf8))
  (func $f_chr (param "c" char) (result char) (canon lift (core func $c_chr)))

  ;; Nested callee + caller exercising flat-param canon lower -> canon lift for
  ;; `list<u16>`, `option<u32>`, `result<u32, u8>`, and `variant { empty, small(u32), big(u64) }`
  (component $callee
    (import "v-coerce" (type $vc (eq $v_coerce)))

    (core module $cm
      (memory (export "memory") 1)
      (global $heap (mut i32) (i32.const 1024))
      (func (export "cabi_realloc") (param $op i32) (param $os i32) (param $align i32) (param $sz i32) (result i32)
        (local $ptr i32)
        (local $mask i32)
        (local.set $mask (i32.sub (local.get $align) (i32.const 1)))
        (local.set $ptr (i32.and (i32.add (global.get $heap) (local.get $mask)) (i32.xor (local.get $mask) (i32.const -1))))
        (global.set $heap (i32.add (local.get $ptr) (local.get $sz)))
        (local.get $ptr))

      ;; Sum list<u16> (flat ptr, len) -> u32
      (func (export "sum_u16") (param $p i32) (param $l i32) (result i32)
        (local $i i32)
        (local $acc i32)
        (block $done
          (loop $lp
            (br_if $done (i32.ge_u (local.get $i) (local.get $l)))
            (local.set $acc (i32.add (local.get $acc) (i32.load16_u (i32.add (local.get $p) (i32.mul (local.get $i) (i32.const 2))))))
            (local.set $i (i32.add (local.get $i) (i32.const 1)))
            (br $lp)))
        (local.get $acc))

      ;; Consume option<u32> (tag, val) -> val if some else 999
      (func (export "unwrap_opt") (param $t i32) (param $v i32) (result i32)
        (if (result i32) (local.get $t) (then (local.get $v)) (else (i32.const 999))))

      ;; Consume result<u32, u8> (tag, val) -> val if ok else val + 1000
      (func (export "eval_res") (param $t i32) (param $v i32) (result i32)
        (if (result i32) (local.get $t) (then (i32.add (local.get $v) (i32.const 1000))) (else (local.get $v))))

      ;; Consume variant { empty, small(u32), big(u64) } (tag: i32, pay: i64) -> u64
      (func (export "eval_vc") (param $t i32) (param $pay i64) (result i64)
        (if (result i64) (i32.eqz (local.get $t))
          (then (i64.const 0))
          (else
            (if (result i64) (i32.eq (local.get $t) (i32.const 1))
              (then (i64.add (i64.and (local.get $pay) (i64.const 0xFFFFFFFF)) (i64.const 100)))
              (else (i64.add (local.get $pay) (i64.const 1)))))))
    )
    (core instance $ci (instantiate $cm))
    (alias core export $ci "memory" (core memory $cmem))
    (alias core export $ci "cabi_realloc" (core func $crealloc))
    (alias core export $ci "sum_u16" (core func $c_sum))
    (alias core export $ci "unwrap_opt" (core func $c_opt))
    (alias core export $ci "eval_res" (core func $c_res))
    (alias core export $ci "eval_vc" (core func $c_vc))

    (func $f_sum (param "xs" (list u16)) (result u32) (canon lift (core func $c_sum) (memory $cmem) (realloc $crealloc)))
    (func $f_opt (param "x" (option u32)) (result u32) (canon lift (core func $c_opt)))
    (func $f_res (param "x" (result u32 (error u8))) (result u32) (canon lift (core func $c_res)))
    (func $f_vc (param "v" $vc) (result u64) (canon lift (core func $c_vc)))

    (export "sum-u16" (func $f_sum))
    (export "unwrap-opt" (func $f_opt))
    (export "eval-res" (func $f_res))
    (export "eval-vc" (func $f_vc))
  )

  (component $caller
    (import "v-coerce" (type $vc (eq $v_coerce)))
    (import "sum-u16" (func $imp_sum (param "xs" (list u16)) (result u32)))
    (import "unwrap-opt" (func $imp_opt (param "x" (option u32)) (result u32)))
    (import "eval-res" (func $imp_res (param "x" (result u32 (error u8))) (result u32)))
    (import "eval-vc" (func $imp_vc (param "v" $vc) (result u64)))

    (core module $mm
      (memory (export "memory") 1)
      (global $heap (mut i32) (i32.const 1024))
      (func (export "cabi_realloc") (param $op i32) (param $os i32) (param $align i32) (param $sz i32) (result i32)
        (local $ptr i32)
        (local $mask i32)
        (local.set $mask (i32.sub (local.get $align) (i32.const 1)))
        (local.set $ptr (i32.and (i32.add (global.get $heap) (local.get $mask)) (i32.xor (local.get $mask) (i32.const -1))))
        (global.set $heap (i32.add (local.get $ptr) (local.get $sz)))
        (local.get $ptr))
    )
    (core instance $mi (instantiate $mm))
    (alias core export $mi "memory" (core memory $mem))
    (alias core export $mi "cabi_realloc" (core func $realloc))

    (core func $l_sum (canon lower (func $imp_sum) (memory $mem)))
    (core func $l_opt (canon lower (func $imp_opt)))
    (core func $l_res (canon lower (func $imp_res)))
    (core func $l_vc (canon lower (func $imp_vc)))

    (core instance $env
      (export "memory" (memory $mem))
      (export "sum" (func $l_sum))
      (export "opt" (func $l_opt))
      (export "res" (func $l_res))
      (export "vc" (func $l_vc)))

    (core module $drv
      (import "env" "memory" (memory 1))
      (import "env" "sum" (func $sum (param i32 i32) (result i32)))
      (import "env" "opt" (func $opt (param i32 i32) (result i32)))
      (import "env" "res" (func $res (param i32 i32) (result i32)))
      (import "env" "vc" (func $vc (param i32 i64) (result i64)))

      (func (export "p_sum") (param i32 i32) (result i32) (call $sum (local.get 0) (local.get 1)))
      (func (export "p_opt") (param i32 i32) (result i32) (call $opt (local.get 0) (local.get 1)))
      (func (export "p_res") (param i32 i32) (result i32) (call $res (local.get 0) (local.get 1)))
      (func (export "p_vc") (param i32 i64) (result i64) (call $vc (local.get 0) (local.get 1)))
    )
    (core instance $di (instantiate $drv (with "env" (instance $env))))
    (alias core export $di "p_sum" (core func $c_psum))
    (alias core export $di "p_opt" (core func $c_popt))
    (alias core export $di "p_res" (core func $c_pres))
    (alias core export $di "p_vc" (core func $c_pvc))

    (func $f_psum (param "xs" (list u16)) (result u32) (canon lift (core func $c_psum) (memory $mem) (realloc $realloc)))
    (func $f_popt (param "x" (option u32)) (result u32) (canon lift (core func $c_popt)))
    (func $f_pres (param "x" (result u32 (error u8))) (result u32) (canon lift (core func $c_pres)))
    (func $f_pvc (param "v" $vc) (result u64) (canon lift (core func $c_pvc)))

    (export "p-sum" (func $f_psum))
    (export "p-opt" (func $f_popt))
    (export "p-res" (func $f_pres))
    (export "p-vc" (func $f_pvc))
  )

  (instance $cei (instantiate $callee (with "v-coerce" (type $v_coerce))))
  (alias export $cei "sum-u16" (func $ce_sum))
  (alias export $cei "unwrap-opt" (func $ce_opt))
  (alias export $cei "eval-res" (func $ce_res))
  (alias export $cei "eval-vc" (func $ce_vc))

  (instance $cri (instantiate $caller
    (with "v-coerce" (type $v_coerce))
    (with "sum-u16" (func $ce_sum))
    (with "unwrap-opt" (func $ce_opt))
    (with "eval-res" (func $ce_res))
    (with "eval-vc" (func $ce_vc))))
  (alias export $cri "p-sum" (func $out_sum))
  (alias export $cri "p-opt" (func $out_opt))
  (alias export $cri "p-res" (func $out_res))
  (alias export $cri "p-vc" (func $out_vc))

  (export "id-f1" (func $f_f1))
  (export "id-f12" (func $f_f12))
  (export "id-f20" (func $f_f20))
  (export "id-f32" (func $f_f32))
  (export "id-frec" (func $f_frec))
  (export "echo-str" (func $f_str))
  (export "echo-char" (func $f_chr))
  (export "p-sum" (func $out_sum))
  (export "p-opt" (func $out_opt))
  (export "p-res" (func $out_res))
  (export "p-vc" (func $out_vc))
)

;; Multi-size flags & empty flags/list
(assert_return (invoke $abi_edges "id-f1" (flags.const)) (flags.const))
(assert_return (invoke $abi_edges "id-f1" (flags.const "a0")) (flags.const "a0"))
(assert_return (invoke $abi_edges "id-f12" (flags.const "b0" "b11")) (flags.const "b0" "b11"))
(assert_return (invoke $abi_edges "id-f20" (flags.const "c1" "c19")) (flags.const "c1" "c19"))
(assert_return (invoke $abi_edges "id-f32" (flags.const "d0" "d15" "d31")) (flags.const "d0" "d15" "d31"))
(assert_return
  (invoke $abi_edges "id-frec"
    (record.const (field "a" flags.const "a0") (field "b" flags.const "b0" "b11") (field "c" flags.const "c1" "c19")))
  (record.const (field "a" flags.const "a0") (field "b" flags.const "b0" "b11") (field "c" flags.const "c1" "c19")))

;; Valid 2/3/4-byte UTF-8 boundary strings & chars (incl. U+0800, U+D7FF, U+1F600, U+50000, U+10FFFF)
(assert_return
  (invoke $abi_edges "echo-str" (str.const "a\u{00e9}\u{0800}\u{d7ff}\u{1f600}\u{50000}\u{10ffff}"))
  (str.const "a\u{00e9}\u{0800}\u{d7ff}\u{1f600}\u{50000}\u{10ffff}"))
(assert_return (invoke $abi_edges "echo-char" (char.const "\u{00e9}")) (char.const "\u{00e9}"))
(assert_return (invoke $abi_edges "echo-char" (char.const "\u{1f600}")) (char.const "\u{1f600}"))

;; Cross-component flat-param canon lower -> canon lift (incl. empty list + variant i64<->i32 coercion)
(assert_return (invoke $abi_edges "p-sum" (list.const)) (u32.const 0))
(assert_return (invoke $abi_edges "p-sum" (list.const (u16.const 10) (u16.const 25) (u16.const 7))) (u32.const 42))
(assert_return (invoke $abi_edges "p-opt" (option.none)) (u32.const 999))
(assert_return (invoke $abi_edges "p-opt" (option.some (u32.const 55))) (u32.const 55))
(assert_return (invoke $abi_edges "p-res" (result.ok (u32.const 12))) (u32.const 12))
(assert_return (invoke $abi_edges "p-res" (result.err (u8.const 7))) (u32.const 1007))
(assert_return (invoke $abi_edges "p-vc" (variant.const "empty")) (u64.const 0))
(assert_return (invoke $abi_edges "p-vc" (variant.const "small" (u32.const 42))) (u64.const 142))
(assert_return (invoke $abi_edges "p-vc" (variant.const "big" (u64.const 5000000000))) (u64.const 5000000001))

;; Invalid UTF-8 edge-case traps (separate top-level components so each is fresh):
;; 1. Overlong 2-byte (0xC0 0xAF)
(component $bad_utf8_overlong2
  (core module $m
    (memory (export "m") 1)
    (data (i32.const 16) "\c0\af")
    (func (export "f") (result i32)
      (i32.store (i32.const 0) (i32.const 16))
      (i32.store (i32.const 4) (i32.const 2))
      (i32.const 0))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "f" (core func $cf))
  (func $f (result string) (canon lift (core func $cf) (memory $mem) string-encoding=utf8))
  (export "f" (func $f))
)
(assert_trap (invoke $bad_utf8_overlong2 "f") "invalid utf-8")

;; 2. UTF-16 surrogate in UTF-8 (0xED 0xA0 0x80 = U+D800)
(component $bad_utf8_surrogate
  (core module $m
    (memory (export "m") 1)
    (data (i32.const 16) "\ed\a0\80")
    (func (export "f") (result i32)
      (i32.store (i32.const 0) (i32.const 16))
      (i32.store (i32.const 4) (i32.const 3))
      (i32.const 0))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "f" (core func $cf))
  (func $f (result string) (canon lift (core func $cf) (memory $mem) string-encoding=utf8))
  (export "f" (func $f))
)
(assert_trap (invoke $bad_utf8_surrogate "f") "invalid utf-8")

;; 3. Above U+10FFFF (0xF4 0x90 0x80 0x80)
(component $bad_utf8_high4
  (core module $m
    (memory (export "m") 1)
    (data (i32.const 16) "\f4\90\80\80")
    (func (export "f") (result i32)
      (i32.store (i32.const 0) (i32.const 16))
      (i32.store (i32.const 4) (i32.const 4))
      (i32.const 0))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "f" (core func $cf))
  (func $f (result string) (canon lift (core func $cf) (memory $mem) string-encoding=utf8))
  (export "f" (func $f))
)
(assert_trap (invoke $bad_utf8_high4 "f") "invalid utf-8")

;; 4. Overlong 4-byte (0xF0 0x80 0x80 0x80)
(component $bad_utf8_overlong4
  (core module $m
    (memory (export "m") 1)
    (data (i32.const 16) "\f0\80\80\80")
    (func (export "f") (result i32)
      (i32.store (i32.const 0) (i32.const 16))
      (i32.store (i32.const 4) (i32.const 4))
      (i32.const 0))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "f" (core func $cf))
  (func $f (result string) (canon lift (core func $cf) (memory $mem) string-encoding=utf8))
  (export "f" (func $f))
)
(assert_trap (invoke $bad_utf8_overlong4 "f") "invalid utf-8")
