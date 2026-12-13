;; Regression suite for Bug 2 (Nested resource borrow lend-count preservation):
;;
;; When component instance A owns resource `r` (handle `h1`), lends `borrow<r>`
;; to an outer call `callee.hold-and-trigger(borrow(h1), own(trig))`, and while
;; `callee` is still active on the stack, `trig`'s destructor runs inside A:
;; 1. Happy path (`$nested_borrow_ok`): `trig`'s destructor makes an inner
;;    lowered call (`helper.noop()`) and an inner lowered call borrowing a
;;    sibling handle (`borr_helper.use-borrow(borrow(h2))`), drops `h2`, and
;;    returns without dropping `h1`. After `callee` returns, A drops `h1`
;;    cleanly and both destructors run.
;; 2. Baseline (`$nested_borrow_trap_direct`): `trig`'s destructor attempts
;;    `resource.drop(h1)` directly while `callee` still holds `borrow(h1)` ->
;;    must trap.
;; 3. Bug 2 core (`$nested_borrow_trap_after_inner_call`): `trig`'s destructor
;;    first makes an inner lowered call (`helper.noop()`) that returns, THEN
;;    attempts `resource.drop(h1)` -> must STILL trap because `h1` is still
;;    lent to the outer `callee` call!
;; 4. Bug 2 sibling borrow (`$nested_borrow_trap_after_sibling_borrow`):
;;    `trig`'s destructor first lends a DIFFERENT handle `h2` to an inner
;;    lowered call (`borr_helper.use-borrow(borrow(h2))`) that returns, drops
;;    `h2` (which succeeds because `h2`'s lend was released), and THEN attempts
;;    `resource.drop(h1)` -> must STILL trap because `h1` is still lent to the
;;    outer `callee` call!

;; Case 1: Happy path (inner lowered calls + sibling borrow + drop after outer return)
(component $nested_borrow_ok
  (component $helper
    (core module $hm
      (func (export "noop") (result i32) (i32.const 7))
    )
    (core instance $hi (instantiate $hm))
    (alias core export $hi "noop" (core func $c_noop))
    (func $f_noop (result u32) (canon lift (core func $c_noop)))
    (export "noop" (func $f_noop))
  )

  (component $borr_helper
    (import "r" (type $r (sub resource)))
    (core func $c_drop (canon resource.drop $r))
    (core instance $ops (export "drop" (func $c_drop)))
    (core module $bhm
      (import "ops" "drop" (func $drop (param i32)))
      (func (export "use_borrow") (param $bh i32) (result i32)
        (call $drop (local.get $bh))
        (i32.const 11))
    )
    (core instance $bhi (instantiate $bhm (with "ops" (instance $ops))))
    (alias core export $bhi "use_borrow" (core func $c_ub))
    (func $f_ub (param "b" (borrow $r)) (result u32) (canon lift (core func $c_ub)))
    (export "use-borrow" (func $f_ub))
  )

  (component $callee
    (import "r" (type $r (sub resource)))
    (import "trig" (type $trig (sub resource)))
    (core func $drop_r (canon resource.drop $r))
    (core func $drop_t (canon resource.drop $trig))
    (core instance $ops
      (export "drop_r" (func $drop_r))
      (export "drop_t" (func $drop_t)))
    (core module $cm
      (import "ops" "drop_r" (func $drop_r (param i32)))
      (import "ops" "drop_t" (func $drop_t (param i32)))
      ;; Drop owned `$trig` FIRST while `$r` borrow handle `$bh` is still alive!
      (func (export "hold_and_trigger") (param $bh i32) (param $th i32) (result i32)
        (call $drop_t (local.get $th))
        (call $drop_r (local.get $bh))
        (i32.const 42))
    )
    (core instance $ci (instantiate $cm (with "ops" (instance $ops))))
    (alias core export $ci "hold_and_trigger" (core func $c_hat))
    (func $f_hat (param "b" (borrow $r)) (param "t" (own $trig)) (result u32)
      (canon lift (core func $c_hat)))
    (export "hold-and-trigger" (func $f_hat))
  )

  (instance $hi (instantiate $helper))
  (alias export $hi "noop" (func $h_noop))
  (core func $l_noop (canon lower (func $h_noop)))

  (core module $rdtor_m
    (global $dropped (mut i32) (i32.const 0))
    (func (export "r_dtor") (param i32)
      (global.set $dropped (i32.add (global.get $dropped) (local.get 0))))
    (func (export "get_dropped") (result i32) (global.get $dropped))
  )
  (core instance $rdtor_i (instantiate $rdtor_m))
  (alias core export $rdtor_i "r_dtor" (core func $c_r_dtor))
  (alias core export $rdtor_i "get_dropped" (core func $c_get_dropped))

  (type $r (resource (rep i32) (dtor $c_r_dtor)))
  (core func $c_r_new (canon resource.new $r))
  (core func $c_r_drop (canon resource.drop $r))

  (instance $bhi (instantiate $borr_helper (with "r" (type $r))))
  (alias export $bhi "use-borrow" (func $bh_ub))
  (core func $l_ub (canon lower (func $bh_ub)))

  (core instance $ctrl_env
    (export "noop" (func $l_noop))
    (export "use_borrow" (func $l_ub))
    (export "r_drop" (func $c_r_drop)))
  (core module $ctrl_m
    (import "env" "noop" (func $noop (result i32)))
    (import "env" "use_borrow" (func $use_borrow (param i32) (result i32)))
    (import "env" "r_drop" (func $r_drop (param i32)))
    (global $aux_h (mut i32) (i32.const 0))
    (global $inner_sum (mut i32) (i32.const 0))
    (func (export "set_aux") (param i32) (global.set $aux_h (local.get 0)))
    (func (export "get_inner_sum") (result i32) (global.get $inner_sum))
    (func (export "trig_dtor") (param i32)
      (global.set $inner_sum
        (i32.add (call $noop) (call $use_borrow (global.get $aux_h))))
      (call $r_drop (global.get $aux_h)))
  )
  (core instance $ctrl_i (instantiate $ctrl_m (with "env" (instance $ctrl_env))))
  (alias core export $ctrl_i "set_aux" (core func $c_set_aux))
  (alias core export $ctrl_i "get_inner_sum" (core func $c_get_inner_sum))
  (alias core export $ctrl_i "trig_dtor" (core func $c_trig_dtor))

  (type $trig (resource (rep i32) (dtor $c_trig_dtor)))
  (core func $c_trig_new (canon resource.new $trig))

  (instance $ci (instantiate $callee (with "r" (type $r)) (with "trig" (type $trig))))
  (alias export $ci "hold-and-trigger" (func $c_hat))
  (core func $l_hat (canon lower (func $c_hat)))

  (core instance $drv_env
    (export "r_new" (func $c_r_new))
    (export "r_drop" (func $c_r_drop))
    (export "trig_new" (func $c_trig_new))
    (export "set_aux" (func $c_set_aux))
    (export "get_inner_sum" (func $c_get_inner_sum))
    (export "get_dropped" (func $c_get_dropped))
    (export "hat" (func $l_hat)))
  (core module $drv_m
    (import "env" "r_new" (func $r_new (param i32) (result i32)))
    (import "env" "r_drop" (func $r_drop (param i32)))
    (import "env" "trig_new" (func $trig_new (param i32) (result i32)))
    (import "env" "set_aux" (func $set_aux (param i32)))
    (import "env" "get_inner_sum" (func $get_inner_sum (result i32)))
    (import "env" "get_dropped" (func $get_dropped (result i32)))
    (import "env" "hat" (func $hat (param i32 i32) (result i32)))
    (func (export "run") (result i32)
      (local $h1 i32)
      (local $h2 i32)
      (local $t i32)
      (local $res i32)
      (local.set $h1 (call $r_new (i32.const 100)))
      (local.set $h2 (call $r_new (i32.const 20)))
      (local.set $t (call $trig_new (i32.const 1)))
      (call $set_aux (local.get $h2))
      (local.set $res (call $hat (local.get $h1) (local.get $t)))
      ;; Outer borrow returned: dropping `$h1` must now succeed!
      (call $r_drop (local.get $h1))
      ;; 42 + (7 + 11) + (20 + 100) = 180
      (i32.add (i32.add (local.get $res) (call $get_inner_sum)) (call $get_dropped)))
  )
  (core instance $drv_i (instantiate $drv_m (with "env" (instance $drv_env))))
  (alias core export $drv_i "run" (core func $c_run))
  (func $f_run (result u32) (canon lift (core func $c_run)))
  (export "run" (func $f_run))
)

(assert_return (invoke $nested_borrow_ok "run") (u32.const 180))

;; Case 2: Baseline — dropping `h1` directly inside `trig_dtor` while `h1` is lent to `callee`
(component $nested_borrow_trap_direct
  (component $callee
    (import "r" (type $r (sub resource)))
    (import "trig" (type $trig (sub resource)))
    (core func $drop_r (canon resource.drop $r))
    (core func $drop_t (canon resource.drop $trig))
    (core instance $ops
      (export "drop_r" (func $drop_r))
      (export "drop_t" (func $drop_t)))
    (core module $cm
      (import "ops" "drop_r" (func $drop_r (param i32)))
      (import "ops" "drop_t" (func $drop_t (param i32)))
      (func (export "hold_and_trigger") (param $bh i32) (param $th i32) (result i32)
        (call $drop_t (local.get $th))
        (call $drop_r (local.get $bh))
        (i32.const 42))
    )
    (core instance $ci (instantiate $cm (with "ops" (instance $ops))))
    (alias core export $ci "hold_and_trigger" (core func $c_hat))
    (func $f_hat (param "b" (borrow $r)) (param "t" (own $trig)) (result u32)
      (canon lift (core func $c_hat)))
    (export "hold-and-trigger" (func $f_hat))
  )

  (type $r (resource (rep i32)))
  (core func $c_r_new (canon resource.new $r))
  (core func $c_r_drop (canon resource.drop $r))

  (core instance $ctrl_env (export "r_drop" (func $c_r_drop)))
  (core module $ctrl_m
    (import "env" "r_drop" (func $r_drop (param i32)))
    (global $held_h (mut i32) (i32.const 0))
    (func (export "set_held") (param i32) (global.set $held_h (local.get 0)))
    (func (export "trig_dtor") (param i32)
      ;; `$held_h` is currently borrowed by `$callee`: MUST TRAP!
      (call $r_drop (global.get $held_h)))
  )
  (core instance $ctrl_i (instantiate $ctrl_m (with "env" (instance $ctrl_env))))
  (alias core export $ctrl_i "set_held" (core func $c_set_held))
  (alias core export $ctrl_i "trig_dtor" (core func $c_trig_dtor))

  (type $trig (resource (rep i32) (dtor $c_trig_dtor)))
  (core func $c_trig_new (canon resource.new $trig))

  (instance $ci (instantiate $callee (with "r" (type $r)) (with "trig" (type $trig))))
  (alias export $ci "hold-and-trigger" (func $c_hat))
  (core func $l_hat (canon lower (func $c_hat)))

  (core instance $drv_env
    (export "r_new" (func $c_r_new))
    (export "trig_new" (func $c_trig_new))
    (export "set_held" (func $c_set_held))
    (export "hat" (func $l_hat)))
  (core module $drv_m
    (import "env" "r_new" (func $r_new (param i32) (result i32)))
    (import "env" "trig_new" (func $trig_new (param i32) (result i32)))
    (import "env" "set_held" (func $set_held (param i32)))
    (import "env" "hat" (func $hat (param i32 i32) (result i32)))
    (func (export "run") (result i32)
      (local $h1 i32)
      (local $t i32)
      (local.set $h1 (call $r_new (i32.const 100)))
      (local.set $t (call $trig_new (i32.const 1)))
      (call $set_held (local.get $h1))
      (call $hat (local.get $h1) (local.get $t)))
  )
  (core instance $drv_i (instantiate $drv_m (with "env" (instance $drv_env))))
  (alias core export $drv_i "run" (core func $c_run))
  (func $f_run (result u32) (canon lift (core func $c_run)))
  (export "run" (func $f_run))
)

(assert_trap (invoke $nested_borrow_trap_direct "run") "cannot remove owned resource while borrowed")

;; Case 3: Bug 2 core regression — inner lowered call `helper.noop()` returns
;; inside `trig_dtor`, then `resource.drop(h1)` MUST STILL TRAP!
(component $nested_borrow_trap_after_inner_call
  (component $helper
    (core module $hm
      (func (export "noop") (result i32) (i32.const 7))
    )
    (core instance $hi (instantiate $hm))
    (alias core export $hi "noop" (core func $c_noop))
    (func $f_noop (result u32) (canon lift (core func $c_noop)))
    (export "noop" (func $f_noop))
  )

  (component $callee
    (import "r" (type $r (sub resource)))
    (import "trig" (type $trig (sub resource)))
    (core func $drop_r (canon resource.drop $r))
    (core func $drop_t (canon resource.drop $trig))
    (core instance $ops
      (export "drop_r" (func $drop_r))
      (export "drop_t" (func $drop_t)))
    (core module $cm
      (import "ops" "drop_r" (func $drop_r (param i32)))
      (import "ops" "drop_t" (func $drop_t (param i32)))
      (func (export "hold_and_trigger") (param $bh i32) (param $th i32) (result i32)
        (call $drop_t (local.get $th))
        (call $drop_r (local.get $bh))
        (i32.const 42))
    )
    (core instance $ci (instantiate $cm (with "ops" (instance $ops))))
    (alias core export $ci "hold_and_trigger" (core func $c_hat))
    (func $f_hat (param "b" (borrow $r)) (param "t" (own $trig)) (result u32)
      (canon lift (core func $c_hat)))
    (export "hold-and-trigger" (func $f_hat))
  )

  (instance $hi (instantiate $helper))
  (alias export $hi "noop" (func $h_noop))
  (core func $l_noop (canon lower (func $h_noop)))

  (type $r (resource (rep i32)))
  (core func $c_r_new (canon resource.new $r))
  (core func $c_r_drop (canon resource.drop $r))

  (core instance $ctrl_env
    (export "noop" (func $l_noop))
    (export "r_drop" (func $c_r_drop)))
  (core module $ctrl_m
    (import "env" "noop" (func $noop (result i32)))
    (import "env" "r_drop" (func $r_drop (param i32)))
    (global $held_h (mut i32) (i32.const 0))
    (func (export "set_held") (param i32) (global.set $held_h (local.get 0)))
    (func (export "trig_dtor") (param i32)
      ;; Inner lowered call returns: must NOT clear outer lend count of `$held_h`!
      (drop (call $noop))
      ;; `$held_h` is STILL borrowed by `$callee`: MUST TRAP!
      (call $r_drop (global.get $held_h)))
  )
  (core instance $ctrl_i (instantiate $ctrl_m (with "env" (instance $ctrl_env))))
  (alias core export $ctrl_i "set_held" (core func $c_set_held))
  (alias core export $ctrl_i "trig_dtor" (core func $c_trig_dtor))

  (type $trig (resource (rep i32) (dtor $c_trig_dtor)))
  (core func $c_trig_new (canon resource.new $trig))

  (instance $ci (instantiate $callee (with "r" (type $r)) (with "trig" (type $trig))))
  (alias export $ci "hold-and-trigger" (func $c_hat))
  (core func $l_hat (canon lower (func $c_hat)))

  (core instance $drv_env
    (export "r_new" (func $c_r_new))
    (export "trig_new" (func $c_trig_new))
    (export "set_held" (func $c_set_held))
    (export "hat" (func $l_hat)))
  (core module $drv_m
    (import "env" "r_new" (func $r_new (param i32) (result i32)))
    (import "env" "trig_new" (func $trig_new (param i32) (result i32)))
    (import "env" "set_held" (func $set_held (param i32)))
    (import "env" "hat" (func $hat (param i32 i32) (result i32)))
    (func (export "run") (result i32)
      (local $h1 i32)
      (local $t i32)
      (local.set $h1 (call $r_new (i32.const 100)))
      (local.set $t (call $trig_new (i32.const 1)))
      (call $set_held (local.get $h1))
      (call $hat (local.get $h1) (local.get $t)))
  )
  (core instance $drv_i (instantiate $drv_m (with "env" (instance $drv_env))))
  (alias core export $drv_i "run" (core func $c_run))
  (func $f_run (result u32) (canon lift (core func $c_run)))
  (export "run" (func $f_run))
)

(assert_trap (invoke $nested_borrow_trap_after_inner_call "run") "cannot remove owned resource while borrowed")

;; Case 4: Bug 2 sibling borrow regression — inner lowered call borrows a
;; DIFFERENT handle `h2` and returns; dropping `h2` succeeds, then dropping
;; `h1` MUST STILL TRAP!
(component $nested_borrow_trap_after_sibling_borrow
  (component $borr_helper
    (import "r" (type $r (sub resource)))
    (core func $c_drop (canon resource.drop $r))
    (core instance $ops (export "drop" (func $c_drop)))
    (core module $bhm
      (import "ops" "drop" (func $drop (param i32)))
      (func (export "use_borrow") (param $bh i32) (result i32)
        (call $drop (local.get $bh))
        (i32.const 11))
    )
    (core instance $bhi (instantiate $bhm (with "ops" (instance $ops))))
    (alias core export $bhi "use_borrow" (core func $c_ub))
    (func $f_ub (param "b" (borrow $r)) (result u32) (canon lift (core func $c_ub)))
    (export "use-borrow" (func $f_ub))
  )

  (component $callee
    (import "r" (type $r (sub resource)))
    (import "trig" (type $trig (sub resource)))
    (core func $drop_r (canon resource.drop $r))
    (core func $drop_t (canon resource.drop $trig))
    (core instance $ops
      (export "drop_r" (func $drop_r))
      (export "drop_t" (func $drop_t)))
    (core module $cm
      (import "ops" "drop_r" (func $drop_r (param i32)))
      (import "ops" "drop_t" (func $drop_t (param i32)))
      (func (export "hold_and_trigger") (param $bh i32) (param $th i32) (result i32)
        (call $drop_t (local.get $th))
        (call $drop_r (local.get $bh))
        (i32.const 42))
    )
    (core instance $ci (instantiate $cm (with "ops" (instance $ops))))
    (alias core export $ci "hold_and_trigger" (core func $c_hat))
    (func $f_hat (param "b" (borrow $r)) (param "t" (own $trig)) (result u32)
      (canon lift (core func $c_hat)))
    (export "hold-and-trigger" (func $f_hat))
  )

  (type $r (resource (rep i32)))
  (core func $c_r_new (canon resource.new $r))
  (core func $c_r_drop (canon resource.drop $r))

  (instance $bhi (instantiate $borr_helper (with "r" (type $r))))
  (alias export $bhi "use-borrow" (func $bh_ub))
  (core func $l_ub (canon lower (func $bh_ub)))

  (core instance $ctrl_env
    (export "use_borrow" (func $l_ub))
    (export "r_drop" (func $c_r_drop)))
  (core module $ctrl_m
    (import "env" "use_borrow" (func $use_borrow (param i32) (result i32)))
    (import "env" "r_drop" (func $r_drop (param i32)))
    (global $held_h (mut i32) (i32.const 0))
    (global $aux_h (mut i32) (i32.const 0))
    (func (export "set_handles") (param i32 i32)
      (global.set $held_h (local.get 0))
      (global.set $aux_h (local.get 1)))
    (func (export "trig_dtor") (param i32)
      ;; Inner call borrows `$aux_h` and returns -> releases ONLY `$aux_h`'s lend!
      (drop (call $use_borrow (global.get $aux_h)))
      ;; Dropping `$aux_h` succeeds because its lend count returned to 0.
      (call $r_drop (global.get $aux_h))
      ;; `$held_h` is STILL borrowed by `$callee`: MUST TRAP!
      (call $r_drop (global.get $held_h)))
  )
  (core instance $ctrl_i (instantiate $ctrl_m (with "env" (instance $ctrl_env))))
  (alias core export $ctrl_i "set_handles" (core func $c_set_handles))
  (alias core export $ctrl_i "trig_dtor" (core func $c_trig_dtor))

  (type $trig (resource (rep i32) (dtor $c_trig_dtor)))
  (core func $c_trig_new (canon resource.new $trig))

  (instance $ci (instantiate $callee (with "r" (type $r)) (with "trig" (type $trig))))
  (alias export $ci "hold-and-trigger" (func $c_hat))
  (core func $l_hat (canon lower (func $c_hat)))

  (core instance $drv_env
    (export "r_new" (func $c_r_new))
    (export "trig_new" (func $c_trig_new))
    (export "set_handles" (func $c_set_handles))
    (export "hat" (func $l_hat)))
  (core module $drv_m
    (import "env" "r_new" (func $r_new (param i32) (result i32)))
    (import "env" "trig_new" (func $trig_new (param i32) (result i32)))
    (import "env" "set_handles" (func $set_handles (param i32 i32)))
    (import "env" "hat" (func $hat (param i32 i32) (result i32)))
    (func (export "run") (result i32)
      (local $h1 i32)
      (local $h2 i32)
      (local $t i32)
      (local.set $h1 (call $r_new (i32.const 100)))
      (local.set $h2 (call $r_new (i32.const 20)))
      (local.set $t (call $trig_new (i32.const 1)))
      (call $set_handles (local.get $h1) (local.get $h2))
      (call $hat (local.get $h1) (local.get $t)))
  )
  (core instance $drv_i (instantiate $drv_m (with "env" (instance $drv_env))))
  (alias core export $drv_i "run" (core func $c_run))
  (func $f_run (result u32) (canon lift (core func $c_run)))
  (export "run" (func $f_run))
)

(assert_trap (invoke $nested_borrow_trap_after_sibling_borrow "run") "cannot remove owned resource while borrowed")
