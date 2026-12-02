;; Core Wasm i32 & i64 operations: unsigned div/rem, shifts (incl. modulo shift
;; widths & signed shift-right), rotations, bitops, sign-ext, and all comparisons.

(module
  ;; i32 unsigned div & shifts & rotations
  (func (export "div_u32") (param i32 i32) (result i32)
    (i32.div_u (local.get 0) (local.get 1)))

  (func (export "shifts32") (param i32 i32) (result i32 i32 i32)
    (i32.shl (local.get 0) (local.get 1))
    (i32.shr_s (local.get 0) (local.get 1))
    (i32.shr_u (local.get 0) (local.get 1)))

  (func (export "rots32") (param i32 i32) (result i32 i32)
    (i32.rotl (local.get 0) (local.get 1))
    (i32.rotr (local.get 0) (local.get 1)))

  ;; Pack all 10 i32 comparisons into a 10-bit mask:
  ;; bit 0=eq, 1=ne, 2=lt_s, 3=lt_u, 4=le_s, 5=le_u, 6=gt_s, 7=gt_u, 8=ge_s, 9=ge_u
  (func (export "cmp32") (param $a i32) (param $b i32) (result i32)
    (i32.or (i32.eq (local.get $a) (local.get $b))
      (i32.or (i32.shl (i32.ne (local.get $a) (local.get $b)) (i32.const 1))
        (i32.or (i32.shl (i32.lt_s (local.get $a) (local.get $b)) (i32.const 2))
          (i32.or (i32.shl (i32.lt_u (local.get $a) (local.get $b)) (i32.const 3))
            (i32.or (i32.shl (i32.le_s (local.get $a) (local.get $b)) (i32.const 4))
              (i32.or (i32.shl (i32.le_u (local.get $a) (local.get $b)) (i32.const 5))
                (i32.or (i32.shl (i32.gt_s (local.get $a) (local.get $b)) (i32.const 6))
                  (i32.or (i32.shl (i32.gt_u (local.get $a) (local.get $b)) (i32.const 7))
                    (i32.or (i32.shl (i32.ge_s (local.get $a) (local.get $b)) (i32.const 8))
                      (i32.shl (i32.ge_u (local.get $a) (local.get $b)) (i32.const 9))))))))))))

  ;; i64 arithmetic & bitwise
  (func (export "arith64") (param $a i64) (param $b i64) (result i64 i64 i64 i64)
    (i64.sub (local.get $a) (local.get $b))
    (i64.mul (local.get $a) (local.get $b))
    (i64.div_u (local.get $a) (local.get $b))
    (i64.rem_u (local.get $a) (local.get $b)))

  (func (export "div_s64") (param i64 i64) (result i64)
    (i64.div_s (local.get 0) (local.get 1)))

  (func (export "rem_s64") (param i64 i64) (result i64)
    (i64.rem_s (local.get 0) (local.get 1)))

  (func (export "div_u64") (param i64 i64) (result i64)
    (i64.div_u (local.get 0) (local.get 1)))

  (func (export "rem_u64") (param i64 i64) (result i64)
    (i64.rem_u (local.get 0) (local.get 1)))

  (func (export "bit64") (param $a i64) (param $b i64) (result i64 i64)
    (i64.or (local.get $a) (local.get $b))
    (i64.xor (local.get $a) (local.get $b)))

  (func (export "shifts64") (param i64 i64) (result i64 i64 i64)
    (i64.shl (local.get 0) (local.get 1))
    (i64.shr_s (local.get 0) (local.get 1))
    (i64.shr_u (local.get 0) (local.get 1)))

  (func (export "rots64") (param i64 i64) (result i64 i64)
    (i64.rotl (local.get 0) (local.get 1))
    (i64.rotr (local.get 0) (local.get 1)))

  (func (export "unary64") (param $x i64) (result i64 i64 i64 i32 i64)
    (i64.clz (local.get $x))
    (i64.ctz (local.get $x))
    (i64.popcnt (local.get $x))
    (i64.eqz (local.get $x))
    (i64.extend16_s (local.get $x)))

  ;; Pack all 10 i64 comparisons into a 10-bit mask (same bit layout as cmp32)
  (func (export "cmp64") (param $a i64) (param $b i64) (result i32)
    (i32.or (i64.eq (local.get $a) (local.get $b))
      (i32.or (i32.shl (i64.ne (local.get $a) (local.get $b)) (i32.const 1))
        (i32.or (i32.shl (i64.lt_s (local.get $a) (local.get $b)) (i32.const 2))
          (i32.or (i32.shl (i64.lt_u (local.get $a) (local.get $b)) (i32.const 3))
            (i32.or (i32.shl (i64.le_s (local.get $a) (local.get $b)) (i32.const 4))
              (i32.or (i32.shl (i64.le_u (local.get $a) (local.get $b)) (i32.const 5))
                (i32.or (i32.shl (i64.gt_s (local.get $a) (local.get $b)) (i32.const 6))
                  (i32.or (i32.shl (i64.gt_u (local.get $a) (local.get $b)) (i32.const 7))
                    (i32.or (i32.shl (i64.ge_s (local.get $a) (local.get $b)) (i32.const 8))
                      (i32.shl (i64.ge_u (local.get $a) (local.get $b)) (i32.const 9))))))))))))
)

;; i32 unsigned div & shifts (incl. count 36 == count 4 mod 32)
(assert_return (invoke "div_u32" (i32.const -1) (i32.const 2)) (i32.const 0x7FFF_FFFF))
(assert_return (invoke "shifts32" (i32.const -16) (i32.const 34)) (i32.const -64) (i32.const -4) (i32.const 0x3FFF_FFFC))
;; i32 rotations (incl. count 0 and count 33 == 1 mod 32)
(assert_return (invoke "rots32" (i32.const 0x8000_0001) (i32.const 0)) (i32.const 0x8000_0001) (i32.const 0x8000_0001))
(assert_return (invoke "rots32" (i32.const 0x8000_0001) (i32.const 33)) (i32.const 3) (i32.const 0xC000_0000))
;; i32 comparisons: (-1 vs 1): ne(2) | lt_s(4) | le_s(16) | gt_u(128) | ge_u(512) = 662
(assert_return (invoke "cmp32" (i32.const -1) (i32.const 1)) (i32.const 662))
;; (5 vs 5): eq(1) | le_s(16) | le_u(32) | ge_s(256) | ge_u(512) = 817
(assert_return (invoke "cmp32" (i32.const 5) (i32.const 5)) (i32.const 817))
;; (1 vs -1): ne(2) | lt_u(8) | le_u(32) | gt_s(64) | ge_s(256) = 362
(assert_return (invoke "cmp32" (i32.const 1) (i32.const -1)) (i32.const 362))

;; i64 arithmetic, div_s, rem_s, bitwise
(assert_return (invoke "arith64" (i64.const 100) (i64.const 7)) (i64.const 93) (i64.const 700) (i64.const 14) (i64.const 2))
(assert_return (invoke "div_s64" (i64.const -25) (i64.const 4)) (i64.const -6))
(assert_return (invoke "rem_s64" (i64.const -25) (i64.const 4)) (i64.const -1))
(assert_return (invoke "bit64" (i64.const 0xF0F0) (i64.const 0x0FF0)) (i64.const 0xFFF0) (i64.const 0xFF00))
;; i64 shifts (count 66 == 2 mod 64) & rotations (count 0 and 65 == 1 mod 64)
(assert_return (invoke "shifts64" (i64.const -16) (i64.const 66)) (i64.const -64) (i64.const -4) (i64.const 0x3FFF_FFFF_FFFF_FFFC))
(assert_return (invoke "rots64" (i64.const 0x8000_0000_0000_0001) (i64.const 0)) (i64.const 0x8000_0000_0000_0001) (i64.const 0x8000_0000_0000_0001))
(assert_return (invoke "rots64" (i64.const 0x8000_0000_0000_0001) (i64.const 65)) (i64.const 3) (i64.const 0xC000_0000_0000_0000))
;; i64 unary: 0 -> clz=64, ctz=64, popcnt=0, eqz=1, ext16_s=0
(assert_return (invoke "unary64" (i64.const 0)) (i64.const 64) (i64.const 64) (i64.const 0) (i32.const 1) (i64.const 0))
;; 0x8000 -> clz=48, ctz=15, popcnt=1, eqz=0, ext16_s=-32768
(assert_return (invoke "unary64" (i64.const 0x8000)) (i64.const 48) (i64.const 15) (i64.const 1) (i32.const 0) (i64.const -32768))
;; i64 comparisons
(assert_return (invoke "cmp64" (i64.const -1) (i64.const 1)) (i32.const 662))
(assert_return (invoke "cmp64" (i64.const 5) (i64.const 5)) (i32.const 817))
(assert_return (invoke "cmp64" (i64.const 1) (i64.const -1)) (i32.const 362))

;; Division/remainder by zero traps
(assert_trap (invoke "div_u32" (i32.const 1) (i32.const 0)) "integer divide by zero")
(assert_trap (invoke "div_u64" (i64.const 1) (i64.const 0)) "integer divide by zero")
(assert_trap (invoke "rem_u64" (i64.const 1) (i64.const 0)) "integer divide by zero")
