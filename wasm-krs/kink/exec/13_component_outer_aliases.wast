;; Component Model structural features: `(alias outer ...)`, core aliases for
;; global/table/memory, inline `canon lift` exports, and ascribed exports.

(component $top
  (type $pair_def (record (field "a" u32) (field "b" u32)))
  (export $pair "pair" (type $pair_def))

  (core module $shared_mod
    (global (export "g") (mut i32) (i32.const 10))
    (table (export "t") 1 funcref)
    (elem (i32.const 0) $fn)
    (memory (export "m") 1)
    (func $fn (result i32) (i32.const 7))
    (func (export "read_g") (result i32) (global.get 0))
  )

  ;; Nested component using `(alias outer $top ...)` for both a core module and a type
  (component $inner
    (alias outer $top $shared_mod (core module $m_alias))
    (alias outer $top $pair (type $pair_alias))

    (core instance $mi (instantiate $m_alias))
    (alias core export $mi "g" (core global $g))
    (alias core export $mi "t" (core table $t))
    (alias core export $mi "m" (core memory $m))
    (alias core export $mi "read_g" (core func $c_rg))

    (core instance $shared
      (export "g" (global $g))
      (export "t" (table $t))
      (export "m" (memory $m)))

    (core module $user
      (import "s" "g" (global $g (mut i32)))
      (import "s" "t" (table $t 1 funcref))
      (import "s" "m" (memory $m 1))

      (func (export "make_pair") (param $x i32) (result i32)
        (local $v i32)
        (global.set $g (i32.add (global.get $g) (local.get $x)))
        (local.set $v (call_indirect $t (result i32) (i32.const 0)))
        (i32.store (i32.const 32) (global.get $g))
        (i32.store (i32.const 36) (local.get $v))
        (i32.const 32))
    )

    (core instance $ui (instantiate $user (with "s" (instance $shared))))
    (alias core export $ui "make_pair" (core func $c_mk))

    ;; Export aliased nominal type before using it in exported func signature
    (export $pair_out "pair" (type $pair_alias))
    ;; Inline-signature `canon lift` + ascribed export
    (func $f_mk (param "x" u32) (result $pair_out)
      (canon lift (core func $c_mk) (memory $m)))
    (export "make-pair" (func $f_mk))
    (func $f_rg (result u32) (canon lift (core func $c_rg)))
    (export "read-g" (func $f_rg) (func (result u32)))
  )

  (instance $ii (instantiate $inner))
  (alias export $ii "make-pair" (func $out_mk))
  (alias export $ii "read-g" (func $out_rg))

  (export "make-pair" (func $out_mk) (func (param "x" u32) (result $pair)))
  (export "read-g" (func $out_rg))
)

;; Initial global g=10; make-pair(5) sets g=15 and calls table[0]->7
(assert_return
  (invoke "make-pair" (u32.const 5))
  (record.const (field "a" u32.const 15) (field "b" u32.const 7)))
(assert_return (invoke "read-g") (u32.const 15))
