;; Upstream Component Model resource & tail-call canonical edge cases:
;; - borrows passed indirectly via linear memory (both owner and foreign callee)
;; - tail calls (`return_call`) into `canon lower` and `canon resource.{new,rep,drop}`
;; - owner passes `own $r` to callee `$b.drop-it`, which drops `$r` while owner is
;;   active on the stack -> destructor runs cleanly (Canonical ABI permits dtor calls!)

(component $borrow_mem_and_tail
  ;; Owner defines `$tok` and uses `return_call` to invoke `resource.{new,rep,drop}`
  (component $owner
    (core module $dm
      (global $burned (mut i32) (i32.const 0))
      (func (export "dtor") (param i32)
        (global.set $burned (i32.add (global.get $burned) (local.get 0))))
      (func (export "burned") (result i32) (global.get $burned))
    )
    (core instance $di (instantiate $dm))
    (alias core export $di "dtor" (core func $c_dtor))
    (alias core export $di "burned" (core func $c_burned))

    (type $tok (resource (rep i32) (dtor $c_dtor)))
    (core func $c_new (canon resource.new $tok))
    (core func $c_rep (canon resource.rep $tok))
    (core func $c_drop (canon resource.drop $tok))
    (core instance $ops
      (export "new" (func $c_new))
      (export "rep" (func $c_rep))
      (export "drop" (func $c_drop)))

    (core module $im
      (import "ops" "new" (func $new (param i32) (result i32)))
      (import "ops" "rep" (func $rep (param i32) (result i32)))
      (import "ops" "drop" (func $drop (param i32)))
      (memory (export "memory") 1)
      (global $heap (mut i32) (i32.const 1024))
      (func (export "cabi_realloc") (param $op i32) (param $os i32) (param $align i32) (param $sz i32) (result i32)
        (local $ptr i32)
        (local $mask i32)
        (local.set $mask (i32.sub (local.get $align) (i32.const 1)))
        (local.set $ptr (i32.and (i32.add (global.get $heap) (local.get $mask)) (i32.xor (local.get $mask) (i32.const -1))))
        (global.set $heap (i32.add (local.get $ptr) (local.get $sz)))
        (local.get $ptr))

      ;; Tail-call `canon resource.new`, `rep`, `drop`!
      (func $peek_rep (param i32) (result i32)
        (return_call $rep (local.get 0)))
      (func $tail_drop (param i32)
        (return_call $drop (local.get 0)))
      (func (export "mint") (param i32) (result i32)
        (return_call $new (local.get 0)))
      ;; Call tail-called `rep` first, then tail-call `drop`!
      (func (export "burn") (param $h i32) (result i32)
        (local $r i32)
        (local.set $r (call $peek_rep (local.get $h)))
        (call $tail_drop (local.get $h))
        (local.get $r))

      ;; 17-param function (>16 -> indirect memory spill!) containing a `(borrow $tok)` at offset 0!
      ;; Owner receives raw rep directly in memory at offset 0!
      (func (export "owner_spill_borrow") (param $ptr i32) (result i32)
        (i32.add (i32.load (local.get $ptr)) (i32.load (i32.add (local.get $ptr) (i32.const 64)))))
    )
    (core instance $ii (instantiate $im (with "ops" (instance $ops))))
    (alias core export $ii "memory" (core memory $mem))
    (alias core export $ii "cabi_realloc" (core func $realloc))
    (alias core export $ii "mint" (core func $c_mint))
    (alias core export $ii "burn" (core func $c_burn))
    (alias core export $ii "owner_spill_borrow" (core func $c_osb))

    (export $tok_out "tok" (type $tok))
    (func $f_mint (param "v" u32) (result (own $tok_out)) (canon lift (core func $c_mint)))
    (func $f_burn (param "t" (own $tok_out)) (result u32) (canon lift (core func $c_burn)))
    (func $f_burned (result u32) (canon lift (core func $c_burned)))
    (func $f_osb
      (param "b" (borrow $tok_out))
      (param "a1" u32) (param "a2" u32) (param "a3" u32) (param "a4" u32)
      (param "a5" u32) (param "a6" u32) (param "a7" u32) (param "a8" u32)
      (param "a9" u32) (param "a10" u32) (param "a11" u32) (param "a12" u32)
      (param "a13" u32) (param "a14" u32) (param "a15" u32) (param "a16" u32)
      (result u32)
      (canon lift (core func $c_osb) (memory $mem) (realloc $realloc)))

    (export "mint" (func $f_mint))
    (export "burn" (func $f_burn))
    (export "burned" (func $f_burned))
    (export "owner-spill-borrow" (func $f_osb))
  )

  ;; Foreign inspector receiving `(borrow $tok)` inside a 17-param spilled indirect block
  (component $foreign
    (import "tok" (type $tok (sub resource)))
    (import "owner-spill-borrow" (func $osb
      (param "b" (borrow $tok))
      (param "a1" u32) (param "a2" u32) (param "a3" u32) (param "a4" u32)
      (param "a5" u32) (param "a6" u32) (param "a7" u32) (param "a8" u32)
      (param "a9" u32) (param "a10" u32) (param "a11" u32) (param "a12" u32)
      (param "a13" u32) (param "a14" u32) (param "a15" u32) (param "a16" u32)
      (result u32)))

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

    (core func $l_osb (canon lower (func $osb) (memory $mem)))
    (core func $c_drop (canon resource.drop $tok))
    (core instance $env
      (export "memory" (memory $mem))
      (export "osb" (func $l_osb))
      (export "drop" (func $c_drop)))

    (core module $fm
      (import "env" "memory" (memory 1))
      (import "env" "osb" (func $osb (param i32) (result i32)))
      (import "env" "drop" (func $drop (param i32)))

      ;; Receives 17-param spilled buffer with foreign borrow handle at offset 0,
      ;; forwards to owner, drops its borrow handle, and returns result!
      (func (export "foreign_spill_borrow") (param $ptr i32) (result i32)
        (local $bh i32)
        (local $res i32)
        (local.set $bh (i32.load (local.get $ptr)))
        (local.set $res (call $osb (local.get $ptr)))
        (call $drop (local.get $bh))
        (local.get $res))
    )
    (core instance $fi (instantiate $fm (with "env" (instance $env))))
    (alias core export $fi "foreign_spill_borrow" (core func $c_fsb))

    (func $f_fsb
      (param "b" (borrow $tok))
      (param "a1" u32) (param "a2" u32) (param "a3" u32) (param "a4" u32)
      (param "a5" u32) (param "a6" u32) (param "a7" u32) (param "a8" u32)
      (param "a9" u32) (param "a10" u32) (param "a11" u32) (param "a12" u32)
      (param "a13" u32) (param "a14" u32) (param "a15" u32) (param "a16" u32)
      (result u32)
      (canon lift (core func $c_fsb) (memory $mem) (realloc $realloc)))
    (export "foreign-spill-borrow" (func $f_fsb))
  )

  ;; Driver component that mints a token, passes it via 17-param indirect memory
  ;; to `$foreign` (which passes it via 17-param indirect memory to `$owner`),
  ;; and tail-calls `burn` via `return_call`!
  (component $driver
    (import "tok" (type $tok (sub resource)))
    (import "mint" (func $mint (param "v" u32) (result (own $tok))))
    (import "burn" (func $burn (param "t" (own $tok)) (result u32)))
    (import "foreign-spill-borrow" (func $fsb
      (param "b" (borrow $tok))
      (param "a1" u32) (param "a2" u32) (param "a3" u32) (param "a4" u32)
      (param "a5" u32) (param "a6" u32) (param "a7" u32) (param "a8" u32)
      (param "a9" u32) (param "a10" u32) (param "a11" u32) (param "a12" u32)
      (param "a13" u32) (param "a14" u32) (param "a15" u32) (param "a16" u32)
      (result u32)))

    (core module $mm (memory (export "memory") 1))
    (core instance $mi (instantiate $mm))
    (alias core export $mi "memory" (core memory $mem))

    (core func $l_mint (canon lower (func $mint)))
    (core func $l_burn (canon lower (func $burn)))
    (core func $l_fsb (canon lower (func $fsb) (memory $mem)))
    (core instance $env
      (export "memory" (memory $mem))
      (export "mint" (func $l_mint))
      (export "burn" (func $l_burn))
      (export "fsb" (func $l_fsb)))

    (core module $dm
      (import "env" "memory" (memory 1))
      (import "env" "mint" (func $mint (param i32) (result i32)))
      (import "env" "burn" (func $burn (param i32) (result i32)))
      (import "env" "fsb" (func $fsb (param i32) (result i32)))

      (func $tail_burn (param i32) (result i32)
        (return_call $burn (local.get 0)))

      (func (export "run") (param $v i32) (param $a16 i32) (result i32)
        (local $h i32)
        (local $res i32)
        (local.set $h (call $mint (local.get $v)))
        ;; Lay out 17 u32s at offset 128: [h, 0, ..., 0, a16]
        (i32.store (i32.const 128) (local.get $h))
        (i32.store (i32.const 192) (local.get $a16))
        (local.set $res (call $fsb (i32.const 128)))
        (i32.add (local.get $res) (call $tail_burn (local.get $h))))
    )
    (core instance $di (instantiate $dm (with "env" (instance $env))))
    (alias core export $di "run" (core func $c_run))
    (func $f_run (param "v" u32) (param "a16" u32) (result u32) (canon lift (core func $c_run)))
    (export "run" (func $f_run))
  )

  (instance $oi (instantiate $owner))
  (alias export $oi "tok" (type $o_tok))
  (alias export $oi "mint" (func $o_mint))
  (alias export $oi "burn" (func $o_burn))
  (alias export $oi "burned" (func $o_burned))
  (alias export $oi "owner-spill-borrow" (func $o_osb))

  (instance $fi (instantiate $foreign
    (with "tok" (type $o_tok))
    (with "owner-spill-borrow" (func $o_osb))))
  (alias export $fi "foreign-spill-borrow" (func $f_fsb))

  (instance $di (instantiate $driver
    (with "tok" (type $o_tok))
    (with "mint" (func $o_mint))
    (with "burn" (func $o_burn))
    (with "foreign-spill-borrow" (func $f_fsb))))
  (alias export $di "run" (func $d_run))

  (export "run" (func $d_run))
  (export "burned" (func $o_burned))
)

;; fsb returns 40 + 2 = 42, tail_burn returns rep = 40 -> 82
(assert_return (invoke $borrow_mem_and_tail "run" (u32.const 40) (u32.const 2)) (u32.const 82))
(assert_return (invoke $borrow_mem_and_tail "burned") (u32.const 40))

;; Callee drops owned resource while owner is active on the call stack:
;; Canonical ABI permits synchronous destructor invocation (otherwise passing `own<R>`
;; to a consuming callee would always trap). Verify the dtor runs and updates state!
(component $dtor_during_callee_drop
  (component $b
    (import "r" (type $r (sub resource)))
    (core func $c_drop (canon resource.drop $r))
    (core instance $ops (export "drop" (func $c_drop)))
    (core module $bm
      (import "ops" "drop" (func $drop (param i32)))
      (func (export "drop_it") (param i32)
        (call $drop (local.get 0)))
    )
    (core instance $bi (instantiate $bm (with "ops" (instance $ops))))
    (alias core export $bi "drop_it" (core func $c_di))
    (func $f_di (param "x" (own $r)) (canon lift (core func $c_di)))
    (export "drop-it" (func $f_di))
  )

  (core module $am_dtor
    (global $dropped (mut i32) (i32.const 0))
    (func (export "dtor") (param i32)
      (global.set $dropped (i32.add (global.get $dropped) (local.get 0))))
    (func (export "get_dropped") (result i32) (global.get $dropped))
  )
  (core instance $ai_dtor (instantiate $am_dtor))
  (alias core export $ai_dtor "dtor" (core func $top_dtor))
  (alias core export $ai_dtor "get_dropped" (core func $top_get_dropped))
  (type $top_r (resource (rep i32) (dtor $top_dtor)))
  (core func $top_new (canon resource.new $top_r))

  (instance $bi (instantiate $b (with "r" (type $top_r))))
  (alias export $bi "drop-it" (func $b_drop_it))
  (core func $l_b_drop (canon lower (func $b_drop_it)))

  (core instance $top_env
    (export "new" (func $top_new))
    (export "drop_it" (func $l_b_drop))
    (export "get_dropped" (func $top_get_dropped)))
  (core module $top_m
    (import "env" "new" (func $new (param i32) (result i32)))
    (import "env" "drop_it" (func $drop_it (param i32)))
    (import "env" "get_dropped" (func $get_dropped (result i32)))
    (func (export "go") (result i32)
      (call $drop_it (call $new (i32.const 9)))
      (call $get_dropped))
  )
  (core instance $top_mi (instantiate $top_m (with "env" (instance $top_env))))
  (alias core export $top_mi "go" (core func $c_top_go))
  (func $f_top_go (result u32) (canon lift (core func $c_top_go)))
  (export "go" (func $f_top_go))
)
(assert_return (invoke $dtor_during_callee_drop "go") (u32.const 9))
