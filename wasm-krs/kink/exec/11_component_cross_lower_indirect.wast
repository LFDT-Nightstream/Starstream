;; Component Model cross-component `canon lower` with `(memory ...)` and `(realloc ...)`:
;; exercises flat->indirect, indirect->flat (>16 params), indirect->indirect,
;; nested strings/records across two separate linear memories, and bad realloc trap.

(component
  (type $info_def (record (field "label" string) (field "total" u32)))
  (export $info "info" (type $info_def))

  ;; Callee component with its own memory and cabi_realloc
  (component $callee
    (type $ci_def (record (field "label" string) (field "total" u32)))
    (export $ci "info" (type $ci_def))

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

      ;; Flat params (str_ptr, str_len, n) -> indirect retptr holding { label: string, total: u32 }
      (func (export "make_info") (param $p i32) (param $l i32) (param $n i32) (result i32)
        (i32.store (i32.const 128) (local.get $p))
        (i32.store (i32.const 132) (local.get $l))
        (i32.store (i32.const 136) (i32.mul (local.get $n) (i32.const 2)))
        (i32.const 128))

      ;; Indirect 17 params (ptr) -> flat u32 sum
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

      ;; Indirect 17 params (ptr) -> indirect retptr holding { label: "sum", total: u32 }
      (data (i32.const 512) "sum")
      (func (export "sum17_info") (param $ptr i32) (result i32)
        (local $i i32)
        (local $acc i32)
        (block $done
          (loop $lp
            (br_if $done (i32.ge_u (local.get $i) (i32.const 17)))
            (local.set $acc (i32.add (local.get $acc) (i32.load (i32.add (local.get $ptr) (i32.mul (local.get $i) (i32.const 4))))))
            (local.set $i (i32.add (local.get $i) (i32.const 1)))
            (br $lp)))
        (i32.store (i32.const 192) (i32.const 512))
        (i32.store (i32.const 196) (i32.const 3))
        (i32.store (i32.const 200) (local.get $acc))
        (i32.const 192))
    )

    (core instance $mi (instantiate $cm))
    (alias core export $mi "memory" (core memory $mem))
    (alias core export $mi "cabi_realloc" (core func $realloc))
    (alias core export $mi "make_info" (core func $c_mk))
    (alias core export $mi "sum17" (core func $c_s17))
    (alias core export $mi "sum17_info" (core func $c_s17i))

    (func $f_mk (param "s" string) (param "n" u32) (result $ci)
      (canon lift (core func $c_mk) (memory $mem) (realloc $realloc) string-encoding=utf8))
    (func $f_s17
      (param "a0" u32) (param "a1" u32) (param "a2" u32) (param "a3" u32)
      (param "a4" u32) (param "a5" u32) (param "a6" u32) (param "a7" u32)
      (param "a8" u32) (param "a9" u32) (param "a10" u32) (param "a11" u32)
      (param "a12" u32) (param "a13" u32) (param "a14" u32) (param "a15" u32)
      (param "a16" u32) (result u32)
      (canon lift (core func $c_s17) (memory $mem) (realloc $realloc)))
    (func $f_s17i
      (param "a0" u32) (param "a1" u32) (param "a2" u32) (param "a3" u32)
      (param "a4" u32) (param "a5" u32) (param "a6" u32) (param "a7" u32)
      (param "a8" u32) (param "a9" u32) (param "a10" u32) (param "a11" u32)
      (param "a12" u32) (param "a13" u32) (param "a14" u32) (param "a15" u32)
      (param "a16" u32) (result $ci)
      (canon lift (core func $c_s17i) (memory $mem) (realloc $realloc) string-encoding=utf8))

    (export "make-info" (func $f_mk))
    (export "sum17" (func $f_s17))
    (export "sum17-info" (func $f_s17i))
  )

  ;; Caller component with its own independent memory and cabi_realloc
  (component $caller
    (import "info" (type $ti (eq $info)))
    (import "make-info" (func $imp_mk (param "s" string) (param "n" u32) (result $ti)))
    (import "sum17" (func $imp_s17
      (param "a0" u32) (param "a1" u32) (param "a2" u32) (param "a3" u32)
      (param "a4" u32) (param "a5" u32) (param "a6" u32) (param "a7" u32)
      (param "a8" u32) (param "a9" u32) (param "a10" u32) (param "a11" u32)
      (param "a12" u32) (param "a13" u32) (param "a14" u32) (param "a15" u32)
      (param "a16" u32) (result u32)))
    (import "sum17-info" (func $imp_s17i
      (param "a0" u32) (param "a1" u32) (param "a2" u32) (param "a3" u32)
      (param "a4" u32) (param "a5" u32) (param "a6" u32) (param "a7" u32)
      (param "a8" u32) (param "a9" u32) (param "a10" u32) (param "a11" u32)
      (param "a12" u32) (param "a13" u32) (param "a14" u32) (param "a15" u32)
      (param "a16" u32) (result $ti)))

    ;; Core shim to provide caller memory & cabi_realloc before lowering imports
    (core module $mem_mod
      (memory (export "memory") 1)
      (global $heap (mut i32) (i32.const 4096))
      (func (export "cabi_realloc") (param $op i32) (param $os i32) (param $align i32) (param $sz i32) (result i32)
        (local $ptr i32)
        (local $mask i32)
        (local.set $mask (i32.sub (local.get $align) (i32.const 1)))
        (local.set $ptr (i32.and (i32.add (global.get $heap) (local.get $mask)) (i32.xor (local.get $mask) (i32.const -1))))
        (global.set $heap (i32.add (local.get $ptr) (local.get $sz)))
        (local.get $ptr))
    )
    (core instance $mem_inst (instantiate $mem_mod))
    (alias core export $mem_inst "memory" (core memory $mem))
    (alias core export $mem_inst "cabi_realloc" (core func $realloc))

    (core func $l_mk (canon lower (func $imp_mk) (memory $mem) (realloc $realloc) string-encoding=utf8))
    (core func $l_s17 (canon lower (func $imp_s17) (memory $mem) (realloc $realloc)))
    (core func $l_s17i (canon lower (func $imp_s17i) (memory $mem) (realloc $realloc) string-encoding=utf8))

    (core instance $env
      (export "memory" (memory $mem))
      (export "mk" (func $l_mk))
      (export "s17" (func $l_s17))
      (export "s17i" (func $l_s17i)))

    (core module $driver
      (import "env" "memory" (memory 1))
      (import "env" "mk" (func $mk (param i32 i32 i32 i32)))
      (import "env" "s17" (func $s17 (param i32) (result i32)))
      (import "env" "s17i" (func $s17i (param i32 i32)))

      ;; Calls lowered make-info (flat params -> indirect retptr=256)
      (func (export "proxy_mk") (param $p i32) (param $l i32) (param $n i32) (result i32)
        (call $mk (local.get $p) (local.get $l) (local.get $n) (i32.const 256))
        (i32.const 256))

      ;; Helper: fill 17 u32s [base, base+1, ..., base+16] at offset 512
      (func $fill17 (param $base i32)
        (local $i i32)
        (block $done
          (loop $lp
            (br_if $done (i32.ge_u (local.get $i) (i32.const 17)))
            (i32.store
              (i32.add (i32.const 512) (i32.mul (local.get $i) (i32.const 4)))
              (i32.add (local.get $base) (local.get $i)))
            (local.set $i (i32.add (local.get $i) (i32.const 1)))
            (br $lp))))

      ;; Calls lowered sum17 (indirect params=512 -> flat u32)
      (func (export "proxy_s17") (param $base i32) (result i32)
        (call $fill17 (local.get $base))
        (call $s17 (i32.const 512)))

      ;; Calls lowered sum17-info (indirect params=512 -> indirect retptr=320)
      (func (export "proxy_s17i") (param $base i32) (result i32)
        (call $fill17 (local.get $base))
        (call $s17i (i32.const 512) (i32.const 320))
        (i32.const 320))
    )

    (core instance $di (instantiate $driver (with "env" (instance $env))))
    (alias core export $di "proxy_mk" (core func $c_pmk))
    (alias core export $di "proxy_s17" (core func $c_ps17))
    (alias core export $di "proxy_s17i" (core func $c_ps17i))

    (export $ti_out "info" (type $ti))
    (func $f_pmk (param "s" string) (param "n" u32) (result $ti_out)
      (canon lift (core func $c_pmk) (memory $mem) (realloc $realloc) string-encoding=utf8))
    (func $f_ps17 (param "base" u32) (result u32)
      (canon lift (core func $c_ps17)))
    (func $f_ps17i (param "base" u32) (result $ti_out)
      (canon lift (core func $c_ps17i) (memory $mem) (realloc $realloc) string-encoding=utf8))

    (export "proxy-mk" (func $f_pmk))
    (export "proxy-s17" (func $f_ps17))
    (export "proxy-s17i" (func $f_ps17i))
  )

  (instance $ce (instantiate $callee))
  (alias export $ce "info" (type $ce_info))
  (alias export $ce "make-info" (func $ce_mk))
  (alias export $ce "sum17" (func $ce_s17))
  (alias export $ce "sum17-info" (func $ce_s17i))

  (instance $cr (instantiate $caller
    (with "info" (type $ce_info))
    (with "make-info" (func $ce_mk))
    (with "sum17" (func $ce_s17))
    (with "sum17-info" (func $ce_s17i))))
  (alias export $cr "proxy-mk" (func $out_mk))
  (alias export $cr "proxy-s17" (func $out_s17))
  (alias export $cr "proxy-s17i" (func $out_s17i))

  (export "proxy-mk" (func $out_mk) (func (param "s" string) (param "n" u32) (result $info)))
  (export "proxy-s17" (func $out_s17))
  (export "proxy-s17i" (func $out_s17i) (func (param "base" u32) (result $info)))
)

(assert_return
  (invoke "proxy-mk" (str.const "hello") (u32.const 21))
  (record.const (field "label" str.const "hello") (field "total" u32.const 42)))
;; sum(1..17) = 153
(assert_return (invoke "proxy-s17" (u32.const 1)) (u32.const 153))
;; sum(10..26) = 17*18 = 306
(assert_return
  (invoke "proxy-s17i" (u32.const 10))
  (record.const (field "label" str.const "sum") (field "total" u32.const 306)))

;; Separate component: bad cabi_realloc returning misaligned/OOB pointer must trap
(component $bad_realloc
  (core module $m
    (memory (export "memory") 1)
    ;; Returns OOB pointer 0x20000 (> 65536)
    (func (export "cabi_realloc") (param i32 i32 i32 i32) (result i32)
      (i32.const 131072))
    (func (export "take_str") (param i32 i32) (result i32)
      (local.get 1))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "memory" (core memory $mem))
  (alias core export $mi "cabi_realloc" (core func $realloc))
  (alias core export $mi "take_str" (core func $c_take))
  (func $f_take (param "s" string) (result u32)
    (canon lift (core func $c_take) (memory $mem) (realloc $realloc) string-encoding=utf8))
  (export "take-str" (func $f_take))
)
(assert_trap (invoke $bad_realloc "take-str" (str.const "boom")) "realloc returned invalid pointer")
