;; Targeted Tier-1 coverage edge cases for Canonical ABI traps, 2-byte enum
;; discriminants, and top-level registered component linking.

;; 1. `canon resource.drop` inside `post-return` (`!may_leave` -> `safe_can_drop_handle_1_1_2`)
(component $drop_in_post_return
  (type $r (resource (rep i32)))
  (core func $c_new (canon resource.new $r))
  (core func $c_drop (canon resource.drop $r))
  (core instance $ops (export "new" (func $c_new)) (export "drop" (func $c_drop)))
  (core module $m
    (import "ops" "new" (func $new (param i32) (result i32)))
    (import "ops" "drop" (func $drop (param i32)))
    (func (export "go") (result i32)
      (call $new (i32.const 42)))
    (func (export "pr") (param $h i32)
      (call $drop (local.get $h)))
  )
  (core instance $mi (instantiate $m (with "ops" (instance $ops))))
  (alias core export $mi "go" (core func $c_go))
  (alias core export $mi "pr" (core func $c_pr))
  (func $f_go (result u32) (canon lift (core func $c_go) (post-return $c_pr)))
  (export "go" (func $f_go))
)
(assert_trap (invoke $drop_in_post_return "go") "cannot leave component instance")

;; 2. Lifted `string` with byte length >= 0x80000000 (`safe_mem_valid_flat_str_2`)
(component $str_len_too_large
  (core module $m
    (memory (export "m") 1)
    (func (export "f") (result i32)
      (i32.store (i32.const 0) (i32.const 0))
      (i32.store (i32.const 4) (i32.const 0x80000000))
      (i32.const 0))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "f" (core func $cf))
  (func $f (result string) (canon lift (core func $cf) (memory $mem) string-encoding=utf8))
  (export "f" (func $f))
)
(assert_trap (invoke $str_len_too_large "f") "string")

;; 3. Unaligned `(list u32)` pointer (`ptr = 1, len = 0`) in spilled return (`safe_mem_valid_list_at_1_1_1_2`)
(component $unaligned_list_ptr
  (core module $m
    (memory (export "m") 1)
    (func (export "f") (result i32)
      (i32.store (i32.const 0) (i32.const 1))
      (i32.store (i32.const 4) (i32.const 0))
      (i32.const 0))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "f" (core func $cf))
  (func $f (result (list u32)) (canon lift (core func $cf) (memory $mem)))
  (export "f" (func $f))
)
(assert_trap (invoke $unaligned_list_ptr "f") "align")

;; 4. List header `(ptr, len)` OOB at aligned offset 65532 (`safe_mem_valid_list_at_2`)
(component $oob_list_header
  (core module $m
    (memory (export "m") 1)
    (func (export "f") (result i32) (i32.const 65532))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "f" (core func $cf))
  (func $f (result (list u32)) (canon lift (core func $cf) (memory $mem)))
  (export "f" (func $f))
)
(assert_trap (invoke $oob_list_header "f") "out of bounds")

;; 5. String header `(ptr, len)` OOB at aligned offset 65532 (`safe_mem_valid_str_at_2`)
(component $oob_str_header
  (core module $m
    (memory (export "m") 1)
    (func (export "f") (result i32) (i32.const 65532))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "f" (core func $cf))
  (func $f (result string) (canon lift (core func $cf) (memory $mem)))
  (export "f" (func $f))
)
(assert_trap (invoke $oob_str_header "f") "out of bounds")

;; 6. `char` in linear memory OOB at aligned offset 65536 (`safe_mem_valid_char_2`)
(component $oob_mem_char
  (core module $m
    (memory (export "m") 1)
    (func (export "f") (result i32) (i32.const 65536))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "f" (core func $cf))
  (func $f (result (tuple char u32)) (canon lift (core func $cf) (memory $mem)))
  (export "f" (func $f))
)
(assert_trap (invoke $oob_mem_char "f") "out of bounds")

;; 7. 1-byte `option` tag OOB at aligned offset 65536 (`safe_mem_read_byte_2`)
(component $oob_option_tag
  (core module $m
    (memory (export "m") 1)
    (func (export "f") (result i32) (i32.const 65536))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "f" (core func $cf))
  (func $f (result (option u32)) (canon lift (core func $cf) (memory $mem)))
  (export "f" (func $f))
)
(assert_trap (invoke $oob_option_tag "f") "out of bounds")

;; 8. 1-byte `enum` discriminant OOB at aligned offset 65536 (`safe_mem_read_lt_2`)
(component $oob_enum_disc
  (type $ab_def (enum "a" "b"))
  (export $ab "ab" (type $ab_def))
  (core module $m
    (memory (export "m") 1)
    (func (export "f") (result i32) (i32.const 65536))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "f" (core func $cf))
  (func $f (result (tuple $ab u32)) (canon lift (core func $cf) (memory $mem)))
  (export "f" (func $f))
)
(assert_trap (invoke $oob_enum_disc "f") "out of bounds")

;; 9. 2-byte discriminant: 257-case enum (`discriminant_byte_size_2`) round-tripped
;;    through both flat ABI and linear-memory ABI (2-byte LE discriminant).
(component $enum_257
  (type $big_enum_def (enum
    "e0" "e1" "e2" "e3" "e4" "e5" "e6" "e7" "e8" "e9" "e10" "e11" "e12" "e13" "e14" "e15"
    "e16" "e17" "e18" "e19" "e20" "e21" "e22" "e23" "e24" "e25" "e26" "e27" "e28" "e29" "e30" "e31"
    "e32" "e33" "e34" "e35" "e36" "e37" "e38" "e39" "e40" "e41" "e42" "e43" "e44" "e45" "e46" "e47"
    "e48" "e49" "e50" "e51" "e52" "e53" "e54" "e55" "e56" "e57" "e58" "e59" "e60" "e61" "e62" "e63"
    "e64" "e65" "e66" "e67" "e68" "e69" "e70" "e71" "e72" "e73" "e74" "e75" "e76" "e77" "e78" "e79"
    "e80" "e81" "e82" "e83" "e84" "e85" "e86" "e87" "e88" "e89" "e90" "e91" "e92" "e93" "e94" "e95"
    "e96" "e97" "e98" "e99" "e100" "e101" "e102" "e103" "e104" "e105" "e106" "e107" "e108" "e109" "e110" "e111"
    "e112" "e113" "e114" "e115" "e116" "e117" "e118" "e119" "e120" "e121" "e122" "e123" "e124" "e125" "e126" "e127"
    "e128" "e129" "e130" "e131" "e132" "e133" "e134" "e135" "e136" "e137" "e138" "e139" "e140" "e141" "e142" "e143"
    "e144" "e145" "e146" "e147" "e148" "e149" "e150" "e151" "e152" "e153" "e154" "e155" "e156" "e157" "e158" "e159"
    "e160" "e161" "e162" "e163" "e164" "e165" "e166" "e167" "e168" "e169" "e170" "e171" "e172" "e173" "e174" "e175"
    "e176" "e177" "e178" "e179" "e180" "e181" "e182" "e183" "e184" "e185" "e186" "e187" "e188" "e189" "e190" "e191"
    "e192" "e193" "e194" "e195" "e196" "e197" "e198" "e199" "e200" "e201" "e202" "e203" "e204" "e205" "e206" "e207"
    "e208" "e209" "e210" "e211" "e212" "e213" "e214" "e215" "e216" "e217" "e218" "e219" "e220" "e221" "e222" "e223"
    "e224" "e225" "e226" "e227" "e228" "e229" "e230" "e231" "e232" "e233" "e234" "e235" "e236" "e237" "e238" "e239"
    "e240" "e241" "e242" "e243" "e244" "e245" "e246" "e247" "e248" "e249" "e250" "e251" "e252" "e253" "e254" "e255"
    "e256"
  ))
  (export $big_enum "big-enum" (type $big_enum_def))
  (core module $m
    (memory (export "m") 1)
    (func (export "id_flat") (param i32) (result i32) (local.get 0))
    (func (export "pair_mem") (param $x i32) (result i32)
      ;; Store 2-byte enum discriminant at offset 0 and u32 tag at offset 4.
      (i32.store16 (i32.const 0) (local.get $x))
      (i32.store (i32.const 4) (i32.const 7))
      (i32.const 0))
  )
  (core instance $mi (instantiate $m))
  (alias core export $mi "m" (core memory $mem))
  (alias core export $mi "id_flat" (core func $c_flat))
  (alias core export $mi "pair_mem" (core func $c_mem))
  (func $f_flat (param "x" $big_enum) (result $big_enum)
    (canon lift (core func $c_flat)))
  (func $f_mem (param "x" $big_enum) (result (tuple $big_enum u32))
    (canon lift (core func $c_mem) (memory $mem)))
  (export "id-flat" (func $f_flat))
  (export "pair-mem" (func $f_mem))
)
(assert_return (invoke $enum_257 "id-flat" (enum.const "e256")) (enum.const "e256"))
(assert_return (invoke $enum_257 "pair-mem" (enum.const "e256")) (tuple.const (enum.const "e256") (u32.const 7)))

;; 10. Top-level `(component $p)` + `(register "p" $p)` imported by a second
;;     top-level component (`get_comp_import_2` + `ritcev_comp`)
(component $prov_comp
  (core module $pm
    (func (export "add1") (param i32) (result i32)
      (i32.add (local.get 0) (i32.const 1)))
  )
  (core instance $pi (instantiate $pm))
  (alias core export $pi "add1" (core func $c_add1))
  (func $f_add1 (param "x" u32) (result u32) (canon lift (core func $c_add1)))
  (export "add1" (func $f_add1))
)
(register "prov-comp" $prov_comp)

(component $cons_comp
  (import "prov-comp" (instance $p
    (export "add1" (func (param "x" u32) (result u32)))
  ))
  (alias export $p "add1" (func $p_add1))
  (core func $l_add1 (canon lower (func $p_add1)))
  (core instance $env (export "add1" (func $l_add1)))
  (core module $cm
    (import "env" "add1" (func $add1 (param i32) (result i32)))
    (func (export "add2") (param i32) (result i32)
      (call $add1 (call $add1 (local.get 0))))
  )
  (core instance $ci (instantiate $cm (with "env" (instance $env))))
  (alias core export $ci "add2" (core func $c_add2))
  (func $f_add2 (param "x" u32) (result u32) (canon lift (core func $c_add2)))
  (export "add2" (func $f_add2))
)
(assert_return (invoke $cons_comp "add2" (u32.const 40)) (u32.const 42))
