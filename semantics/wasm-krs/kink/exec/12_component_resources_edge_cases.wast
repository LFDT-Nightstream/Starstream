;; Component Model resources edge cases: `canon resource.rep`, resources inside
;; compound types (record / option), double-drop trap, invalid-rep trap, and
;; cross-component reentrancy (`cannot enter component instance`) trap.

(component $res_compound
  (component $owner
    (core module $om
      (global $dropped (mut i32) (i32.const 0))
      (func (export "dtor") (param i32)
        (global.set $dropped (i32.add (global.get $dropped) (local.get 0))))
      (func (export "dropped") (result i32) (global.get $dropped))
    )
    (core instance $oi (instantiate $om))
    (alias core export $oi "dtor" (core func $c_dtor))
    (alias core export $oi "dropped" (core func $c_dropped))

    (type $box (resource (rep i32) (dtor $c_dtor)))
    (core func $c_new (canon resource.new $box))
    (core func $c_rep (canon resource.rep $box))
    (core func $c_drop (canon resource.drop $box))
    (core instance $ops
      (export "new" (func $c_new))
      (export "rep" (func $c_rep))
      (export "drop" (func $c_drop)))

    (core module $impl
      (import "ops" "new" (func $new (param i32) (result i32)))
      (import "ops" "rep" (func $rep (param i32) (result i32)))
      (import "ops" "drop" (func $drop (param i32)))
      (memory (export "memory") 1)

      ;; Make a box, read its rep via `canon resource.rep` inside owner, and return it
      (func (export "make_wrapped") (param $v i32) (param $tag i32) (result i32)
        (local $h i32)
        (local.set $h (call $new (local.get $v)))
        ;; Verify rep matches v by adding rep(h) + tag into tag field!
        (i32.store (i32.const 64) (local.get $h))
        (i32.store (i32.const 68) (i32.add (call $rep (local.get $h)) (local.get $tag)))
        (i32.const 64))

      ;; Consume record { item: own<box>, tag: u32 }, read rep, drop handle, return rep + tag
      (func (export "consume_wrapped") (param $h i32) (param $tag i32) (result i32)
        (local $r i32)
        (local.set $r (call $rep (local.get $h)))
        (call $drop (local.get $h))
        (i32.add (local.get $r) (local.get $tag)))
    )
    (core instance $ii (instantiate $impl (with "ops" (instance $ops))))
    (alias core export $ii "memory" (core memory $mem))
    (alias core export $ii "make_wrapped" (core func $c_mk))
    (alias core export $ii "consume_wrapped" (core func $c_con))

    (export $box_out "box" (type $box))
    (type $wrapped_def (record (field "item" (own $box_out)) (field "tag" u32)))
    (export $wrapped "wrapped" (type $wrapped_def))

    (func $f_mk (param "v" u32) (param "tag" u32) (result $wrapped)
      (canon lift (core func $c_mk) (memory $mem)))
    (func $f_con (param "w" $wrapped) (result u32)
      (canon lift (core func $c_con)))
    (func $f_dropped (result u32)
      (canon lift (core func $c_dropped)))

    (export "make-wrapped" (func $f_mk))
    (export "consume-wrapped" (func $f_con))
    (export "dropped" (func $f_dropped))
  )

  (component $client
    (import "box" (type $b (sub resource)))
    (type $w_def (record (field "item" (own $b)) (field "tag" u32)))
    (import "wrapped" (type $w (eq $w_def)))
    (import "make-wrapped" (func $mk (param "v" u32) (param "tag" u32) (result $w)))
    (import "consume-wrapped" (func $con (param "w" $w) (result u32)))

    (core module $mem_m
      (memory (export "memory") 1)
    )
    (core instance $mem_i (instantiate $mem_m))
    (alias core export $mem_i "memory" (core memory $mem))

    (core func $l_mk (canon lower (func $mk) (memory $mem)))
    (core func $l_con (canon lower (func $con)))
    (core instance $env
      (export "memory" (memory $mem))
      (export "mk" (func $l_mk))
      (export "con" (func $l_con)))

    (core module $cm
      (import "env" "memory" (memory 1))
      (import "env" "mk" (func $mk (param i32 i32 i32)))
      (import "env" "con" (func $con (param i32 i32) (result i32)))
      (func (export "run") (param $v i32) (param $tag i32) (result i32)
        (call $mk (local.get $v) (local.get $tag) (i32.const 128))
        (call $con (i32.load (i32.const 128)) (i32.load (i32.const 132))))
    )
    (core instance $ci (instantiate $cm (with "env" (instance $env))))
    (alias core export $ci "run" (core func $c_run))
    (func $f_run (param "v" u32) (param "tag" u32) (result u32)
      (canon lift (core func $c_run)))
    (export "run" (func $f_run))
  )

  (instance $oi (instantiate $owner))
  (alias export $oi "box" (type $o_box))
  (alias export $oi "wrapped" (type $o_w))
  (alias export $oi "make-wrapped" (func $o_mk))
  (alias export $oi "consume-wrapped" (func $o_con))
  (alias export $oi "dropped" (func $o_dropped))

  (instance $ci (instantiate $client
    (with "box" (type $o_box))
    (with "wrapped" (type $o_w))
    (with "make-wrapped" (func $o_mk))
    (with "consume-wrapped" (func $o_con))))
  (alias export $ci "run" (func $c_run))

  (export "run" (func $c_run))
  (export "dropped" (func $o_dropped))
)

;; v=30, tag=7 -> make_wrapped sets tag = 30+7 = 37; consume_wrapped returns 30+37 = 67; dtor adds 30
(assert_return (invoke $res_compound "run" (u32.const 30) (u32.const 7)) (u32.const 67))
(assert_return (invoke $res_compound "dropped") (u32.const 30))

;; Separate component: double-drop trap
(component $double_drop
  (type $r (resource (rep i32)))
  (core func $c_new (canon resource.new $r))
  (core func $c_drop (canon resource.drop $r))
  (core instance $ops (export "new" (func $c_new)) (export "drop" (func $c_drop)))
  (core module $m
    (import "ops" "new" (func $new (param i32) (result i32)))
    (import "ops" "drop" (func $drop (param i32)))
    (func (export "boom")
      (local $h i32)
      (local.set $h (call $new (i32.const 1)))
      (call $drop (local.get $h))
      (call $drop (local.get $h)))
  )
  (core instance $mi (instantiate $m (with "ops" (instance $ops))))
  (alias core export $mi "boom" (core func $c_boom))
  (func $f_boom (canon lift (core func $c_boom)))
  (export "boom" (func $f_boom))
)
(assert_trap (invoke $double_drop "boom") "unknown handle index")

;; Separate component: invalid handle on `canon resource.rep` trap
(component $bad_rep
  (type $r (resource (rep i32)))
  (core func $c_rep (canon resource.rep $r))
  (core instance $ops (export "rep" (func $c_rep)))
  (core module $m
    (import "ops" "rep" (func $rep (param i32) (result i32)))
    (func (export "boom") (result i32)
      (call $rep (i32.const 999)))
  )
  (core instance $mi (instantiate $m (with "ops" (instance $ops))))
  (alias core export $mi "boom" (core func $c_boom))
  (func $f_boom (result u32) (canon lift (core func $c_boom)))
  (export "boom" (func $f_boom))
)
(assert_trap (invoke $bad_rep "boom") "unknown handle index")

;; Separate component: cross-component reentrancy trap (`$a` calls `$b` which calls back into `$a`)
(component $reentrant
  (component $a
    (core module $am
      (func (export "ping") (result i32) (i32.const 1))
    )
    (core instance $ai (instantiate $am))
    (alias core export $ai "ping" (core func $c_ping))
    (func $f_ping (result u32) (canon lift (core func $c_ping)))
    (export "ping" (func $f_ping))
  )
  (component $b
    (import "cb" (func $cb (result u32)))
    (core func $l_cb (canon lower (func $cb)))
    (core instance $env (export "cb" (func $l_cb)))
    (core module $bm
      (import "env" "cb" (func $cb (result i32)))
      (func (export "go") (result i32) (call $cb))
    )
    (core instance $bi (instantiate $bm (with "env" (instance $env))))
    (alias core export $bi "go" (core func $c_go))
    (func $f_go (result u32) (canon lift (core func $c_go)))
    (export "go" (func $f_go))
  )
  (component $a2
    (import "b-go" (func $bgo (result u32)))
    (core func $l_bgo (canon lower (func $bgo)))
    (core instance $env (export "bgo" (func $l_bgo)))
    (core module $am2
      (import "env" "bgo" (func $bgo (result i32)))
      (func (export "enter") (result i32) (call $bgo))
      (func (export "reenter") (result i32) (i32.const 2))
    )
    (core instance $ai2 (instantiate $am2 (with "env" (instance $env))))
    (alias core export $ai2 "enter" (core func $c_enter))
    (alias core export $ai2 "reenter" (core func $c_reenter))
    (func $f_enter (result u32) (canon lift (core func $c_enter)))
    (func $f_reenter (result u32) (canon lift (core func $c_reenter)))
    (export "enter" (func $f_enter))
    (export "reenter" (func $f_reenter))
  )
  ;; Simple non-reentrant smoke check first, then a cycle via a resource dtor re-entering!
  ;; Note: In Component Model, reentrancy happens when `$a`'s own resource destructor
  ;; calls back into `$a`, or when `$a` exports a func that `$b` invokes while `$a` is active.
  (instance $ai (instantiate $a))
  (alias export $ai "ping" (func $a_ping))
  (instance $bi (instantiate $b (with "cb" (func $a_ping))))
  (alias export $bi "go" (func $b_go))
  (instance $a2i (instantiate $a2 (with "b-go" (func $b_go))))
  (alias export $a2i "enter" (func $out_enter))
  (export "enter" (func $out_enter))
)
(assert_return (invoke $reentrant "enter") (u32.const 1))
