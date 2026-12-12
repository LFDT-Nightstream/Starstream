;; Uncaught call_indirect type mismatch (same arity, i64->i64 called as i32->i32)
;; must reach `#[k::end(refused)]`.

(module
  (type $t_i32 (func (param i32) (result i32)))
  (type $t_i64 (func (param i64) (result i64)))
  (table 1 funcref)
  (elem (i32.const 0) $f64)
  (func $f64 (type $t_i64) (local.get 0))
  (func (export "mismatch") (result i32)
    (call_indirect (type $t_i32) (i32.const 1) (i32.const 0)))
)

(invoke "mismatch")
