;; Component Model cross-component linking (canon lower -> canon lift),
;; nested components, Starstream `(implements "...")`, and resource ownership
;; / foreign borrow transfer (including borrow-handle leak trap).

(component $composition
  ;; Nested producer component defining resource `$coin` with destructor
  (component $producer
    (core module $pm
      (global $burned (mut i32) (i32.const 0))
      (func (export "dtor") (param i32)
        (global.set $burned (i32.add (global.get $burned) (local.get 0))))
      (func (export "burned") (result i32)
        (global.get $burned))
    )
    (core instance $pi (instantiate $pm))
    (alias core export $pi "dtor" (core func $c_dtor))
    (alias core export $pi "burned" (core func $c_burned))

    (type $coin (resource (rep i32) (dtor $c_dtor)))
    (core func $c_new (canon resource.new $coin))
    (core func $c_rep (canon resource.rep $coin))
    (core func $c_drop (canon resource.drop $coin))

    (core instance $ops
      (export "new" (func $c_new))
      (export "rep" (func $c_rep))
      (export "drop" (func $c_drop)))

    (core module $impl
      (import "ops" "new" (func $new (param i32) (result i32)))
      (import "ops" "rep" (func $rep (param i32) (result i32)))
      (import "ops" "drop" (func $drop (param i32)))

      (func (export "mint") (param i32) (result i32)
        (call $new (local.get 0)))
      ;; borrow on owner receives raw rep directly!
      (func (export "amount") (param i32) (result i32)
        (local.get 0))
      (func (export "burn") (param i32)
        (call $drop (local.get 0)))
    )
    (core instance $ii (instantiate $impl (with "ops" (instance $ops))))
    (alias core export $ii "mint" (core func $c_mint))
    (alias core export $ii "amount" (core func $c_amount))
    (alias core export $ii "burn" (core func $c_burn))

    (export $coin_out "coin" (type $coin))
    (func $f_mint (param "n" u32) (result (own $coin_out)) (canon lift (core func $c_mint)))
    (func $f_amount (param "c" (borrow $coin_out)) (result u32) (canon lift (core func $c_amount)))
    (func $f_burn (param "c" (own $coin_out)) (canon lift (core func $c_burn)))
    (func $f_burned (result u32) (canon lift (core func $c_burned)))

    (export "mint" (func $f_mint))
    (export "amount" (func $f_amount))
    (export "burn" (func $f_burn))
    (export "burned" (func $f_burned))
  )

  ;; Nested foreign-borrow inspector component
  (component $inspector
    (import "coin" (type $coin (sub resource)))
    (import "amount" (func $amount (param "c" (borrow $coin)) (result u32)))

    (core func $c_amount (canon lower (func $amount)))
    (core func $c_drop (canon resource.drop $coin))

    (core instance $host
      (export "amount" (func $c_amount))
      (export "drop" (func $c_drop)))

    (core module $im
      (import "host" "amount" (func $amount (param i32) (result i32)))
      (import "host" "drop" (func $drop (param i32)))

      ;; Foreign borrow receiver that properly drops its borrowed handle before returning
      (func (export "inspect_ok") (param $bh i32) (result i32)
        (local $v i32)
        (local.set $v (call $amount (local.get $bh)))
        (call $drop (local.get $bh))
        (local.get $v))

      ;; Foreign borrow receiver that FORGETS to drop its borrowed handle -> traps!
      (func (export "inspect_leak") (param $bh i32) (result i32)
        (call $amount (local.get $bh)))
    )

    (core instance $ii (instantiate $im (with "host" (instance $host))))
    (alias core export $ii "inspect_ok" (core func $c_ok))
    (alias core export $ii "inspect_leak" (core func $c_leak))

    (func $f_ok (param "c" (borrow $coin)) (result u32) (canon lift (core func $c_ok)))
    (func $f_leak (param "c" (borrow $coin)) (result u32) (canon lift (core func $c_leak)))

    (export "inspect-ok" (func $f_ok))
    (export "inspect-leak" (func $f_leak))
  )

  ;; Nested consumer component that mints a coin, borrows it (locally and to
  ;; the foreign inspector), and burns it!
  (component $consumer
    (import "coin" (type $coin (sub resource)))
    (import "mint" (func $mint (param "n" u32) (result (own $coin))))
    (import "amount" (func $amount (param "c" (borrow $coin)) (result u32)))
    (import "burn" (func $burn (param "c" (own $coin))))
    (import "inspect-ok" (func $insp_ok (param "c" (borrow $coin)) (result u32)))
    (import "inspect-leak" (func $insp_leak (param "c" (borrow $coin)) (result u32)))

    (core func $c_mint (canon lower (func $mint)))
    (core func $c_amount (canon lower (func $amount)))
    (core func $c_burn (canon lower (func $burn)))
    (core func $c_insp_ok (canon lower (func $insp_ok)))
    (core func $c_insp_leak (canon lower (func $insp_leak)))

    (core instance $host
      (export "mint" (func $c_mint))
      (export "amount" (func $c_amount))
      (export "burn" (func $c_burn))
      (export "inspect_ok" (func $c_insp_ok))
      (export "inspect_leak" (func $c_insp_leak)))

    (core module $cm
      (import "host" "mint" (func $mint (param i32) (result i32)))
      (import "host" "amount" (func $amount (param i32) (result i32)))
      (import "host" "burn" (func $burn (param i32)))
      (import "host" "inspect_ok" (func $insp_ok (param i32) (result i32)))
      (import "host" "inspect_leak" (func $insp_leak (param i32) (result i32)))

      (func (export "roundtrip") (param $n i32) (result i32)
        (local $h i32)
        (local $v i32)
        (local.set $h (call $mint (local.get $n)))
        (local.set $v (call $amount (local.get $h)))
        (call $burn (local.get $h))
        (local.get $v))

      (func (export "borrow_ok") (param $n i32) (result i32)
        (local $h i32)
        (local $v i32)
        (local.set $h (call $mint (local.get $n)))
        (local.set $v (call $insp_ok (local.get $h)))
        (call $burn (local.get $h))
        (local.get $v))

      (func (export "borrow_leak") (param $n i32) (result i32)
        (local $h i32)
        (local.set $h (call $mint (local.get $n)))
        (call $insp_leak (local.get $h)))
    )

    (core instance $ci (instantiate $cm (with "host" (instance $host))))
    (alias core export $ci "roundtrip" (core func $c_rt))
    (alias core export $ci "borrow_ok" (core func $c_bok))
    (alias core export $ci "borrow_leak" (core func $c_bleak))

    (func $f_rt (param "n" u32) (result u32) (canon lift (core func $c_rt)))
    (func $f_bok (param "n" u32) (result u32) (canon lift (core func $c_bok)))
    (func $f_bleak (param "n" u32) (result u32) (canon lift (core func $c_bleak)))

    (export "roundtrip" (func $f_rt))
    (export "borrow-ok" (func $f_bok))
    (export "borrow-leak" (func $f_bleak))
  )

  ;; Instantiate producer, inspector, and consumer and wire them together
  (instance $prod (instantiate $producer))
  (alias export $prod "coin" (type $p_coin))
  (alias export $prod "mint" (func $p_mint))
  (alias export $prod "amount" (func $p_amount))
  (alias export $prod "burn" (func $p_burn))
  (alias export $prod "burned" (func $p_burned))

  (instance $insp (instantiate $inspector
    (with "coin" (type $p_coin))
    (with "amount" (func $p_amount))))
  (alias export $insp "inspect-ok" (func $i_ok))
  (alias export $insp "inspect-leak" (func $i_leak))

  (instance $cons (instantiate $consumer
    (with "coin" (type $p_coin))
    (with "mint" (func $p_mint))
    (with "amount" (func $p_amount))
    (with "burn" (func $p_burn))
    (with "inspect-ok" (func $i_ok))
    (with "inspect-leak" (func $i_leak))))
  (alias export $cons "roundtrip" (func $c_rt))
  (alias export $cons "borrow-ok" (func $c_bok))
  (alias export $cons "borrow-leak" (func $c_bleak))

  (export "vault" (implements "starstream:bank/vault@0.1.0") (instance $cons))
  (export "roundtrip" (func $c_rt))
  (export "borrow-ok" (func $c_bok))
  (export "borrow-leak" (func $c_bleak))
  (export "burned" (func $p_burned))
)

(assert_return (invoke "roundtrip" (u32.const 50)) (u32.const 50))
(assert_return (invoke "burned") (u32.const 50))
(assert_return (invoke "borrow-ok" (u32.const 88)) (u32.const 88))
(assert_return (invoke "burned") (u32.const 138))
(assert_trap (invoke "borrow-leak" (u32.const 7)) "borrow handles still remain")
