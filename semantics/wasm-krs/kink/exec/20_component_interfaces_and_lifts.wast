;; Upstream Component Model interfaces, exported sub-instances, alias forms, and inline lifts:
;; - exported sub-instance invoked via `"iface#func"`
;; - `(alias export ... (component))`, `(alias export ... (component $id))`, `(alias export ... (type))`
;; - `(alias outer ... (component $id))`, `(alias outer ... (core type))`, `(alias outer ... (core type $id))`
;; - inline `canon lift` forms: empty sig with opts (named & unnamed), non-empty sig with opts (unnamed)

(component $app
  (core type $ct (module (export "add" (func (param i32 i32) (result i32)))))

  (component $leaf
    (core module $m
      (memory (export "memory") 1)
      (global $heap (mut i32) (i32.const 1024))
      (global $pr_count (mut i32) (i32.const 0))
      (func (export "cabi_realloc") (param i32 i32 i32 i32) (result i32)
        (local $p i32)
        (local.set $p (global.get $heap))
        (global.set $heap (i32.add (local.get $p) (local.get 3)))
        (local.get $p))
      (func (export "add") (param i32 i32) (result i32)
        (i32.add (local.get 0) (local.get 1)))
      (func (export "bump"))
      (func (export "pr_bump")
        (global.set $pr_count (i32.add (global.get $pr_count) (i32.const 1))))
      (func (export "get_pr") (result i32) (global.get $pr_count))
      (func (export "echo_s") (param $p i32) (param $l i32) (result i32)
        (i32.store (i32.const 0) (local.get $p))
        (i32.store (i32.const 4) (local.get $l))
        (i32.const 0))
    )
    (core instance $mi (instantiate $m))
    (alias core export $mi "memory" (core memory $mem))
    (alias core export $mi "cabi_realloc" (core func $realloc))
    (alias core export $mi "add" (core func $c_add))
    (alias core export $mi "bump" (core func $c_bump))
    (alias core export $mi "pr_bump" (core func $c_pr))
    (alias core export $mi "get_pr" (core func $c_get_pr))
    (alias core export $mi "echo_s" (core func $c_echo))

    ;; Inline lift: empty sig + opts (unnamed and named)
    (func (canon lift (core func $c_bump) (post-return $c_pr)))
    (func $bump2 (canon lift (core func $c_bump) (post-return $c_pr)))
    ;; Inline lift: non-empty sig + opts (unnamed)
    (func (param "s" string) (result string)
      (canon lift (core func $c_echo) (memory $mem) (realloc $realloc)))
    (func $f_add (param "a" u32) (param "b" u32) (result u32) (canon lift (core func $c_add)))
    (func $f_get_pr (result u32) (canon lift (core func $c_get_pr)))

    (export "bump1" (func 0))
    (export "bump2" (func $bump2))
    (export "echo-s" (func 2))
    (export "add" (func $f_add))
    (export "get-pr" (func $f_get_pr))
  )

  ;; Factory component exporting a nested component and a type
  (component $factory
    (alias outer $app $leaf (component $leaf_ref))
    (alias outer $app $ct (core type $ct_ref))
    (alias outer 1 0 (core type))
    (type $pair (tuple u32 u32))
    (export "leaf-comp" (component $leaf_ref))
    (export "pair-ty" (type $pair))
  )

  (instance $fi (instantiate $factory))
  ;; Export aliases for anonymous component, named component, and anonymous type
  (alias export $fi "leaf-comp" (component))
  (alias export $fi "leaf-comp" (component $leaf_c))
  (alias export $fi "pair-ty" (type))

  (instance $math (instantiate $leaf_c))
  (export "math" (instance $math))
)

(assert_return (invoke $app "math#add" (u32.const 19) (u32.const 23)) (u32.const 42))
(assert_return (invoke $app "math#bump1"))
(assert_return (invoke $app "math#bump2"))
(assert_return (invoke $app "math#get-pr") (u32.const 2))
(assert_return (invoke $app "math#echo-s" (str.const "iface-ok")) (str.const "iface-ok"))
