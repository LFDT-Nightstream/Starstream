(module $extensions_core
  ;; Multi-value
  (type $mv (func (param i32 i64) (result i32 i64)))
  (func $multi_value (type $mv) (param $a i32) (param $b i64) (result i32 i64)
    local.get $a
    local.get $b
    block (type $mv) (param i32 i64) (result i32 i64)
      nop
    end
    (block (param i32 i64) (result i32 i64) (nop))
  )

  ;; Sign-extension + saturating-float-to-int
  (func $ext_and_sat
    i32.const 1 i32.extend8_s drop
    i32.const 1 i32.extend16_s drop
    i64.const 1 i64.extend8_s drop
    i64.const 1 i64.extend16_s drop
    i64.const 1 i64.extend32_s drop
    f32.const 1.0 i32.trunc_sat_f32_s drop
    f32.const 1.0 i32.trunc_sat_f32_u drop
    f64.const 1.0 i32.trunc_sat_f64_s drop
    f64.const 1.0 i32.trunc_sat_f64_u drop
    f32.const 1.0 i64.trunc_sat_f32_s drop
    f32.const 1.0 i64.trunc_sat_f32_u drop
    f64.const 1.0 i64.trunc_sat_f64_s drop
    (i64.trunc_sat_f64_u (f64.const 1.0)) drop
  )

  ;; Reference types
  (table $t0 2 funcref)
  (table $t1 2 externref)
  (func $ref_ops (param $e externref)
    ref.null func drop
    ref.null extern ref.is_null drop
    ref.func $ext_and_sat drop
    i32.const 0 table.get drop
    i32.const 0 table.get $t0 drop
    i32.const 0 ref.null func table.set
    i32.const 0 local.get $e table.set $t1
    table.size drop
    table.size $t1 drop
    ref.null func i32.const 1 table.grow drop
    local.get $e i32.const 1 table.grow $t1 drop
    i32.const 0 ref.null func i32.const 1 table.fill
    i32.const 0 local.get $e i32.const 1 table.fill $t1
    local.get $e local.get $e i32.const 1 select (result externref) drop
    i32.const 0 call_indirect $t0 (type $mv)
    drop drop
  )

  ;; Bulk memory & passive/declarative segments
  (memory $m0 1)
  (data "passive0")
  (data $dp "passive1")
  (elem func $ext_and_sat)
  (elem $ep funcref (item ref.func $ext_and_sat) (ref.null func))
  (elem declare func $ext_and_sat)
  (elem $ed declare funcref (ref.func $ext_and_sat))
  (elem (i32.const 0) func $ext_and_sat)
  (elem $ea1 (i32.const 0) funcref (ref.func $ext_and_sat))
  (elem (table $t0) (i32.const 0) func $ext_and_sat)
  (elem $ea2 (table $t0) (offset i32.const 0) funcref (item ref.null func))
  (func $bulk_ops
    i32.const 0 i32.const 0 i32.const 4 memory.init $dp
    i32.const 0 i32.const 0 i32.const 4 memory.init $m0 $dp
    data.drop $dp
    i32.const 0 i32.const 0 i32.const 4 memory.copy
    i32.const 0 i32.const 0 i32.const 4 memory.copy $m0 $m0
    i32.const 0 i32.const 0 i32.const 4 memory.fill
    i32.const 0 i32.const 0 i32.const 4 memory.fill $m0
    i32.const 0 i32.const 0 i32.const 1 table.init $ep
    i32.const 0 i32.const 0 i32.const 1 table.init $t0 $ep
    elem.drop $ep
    i32.const 0 i32.const 0 i32.const 1 table.copy
    i32.const 0 i32.const 0 i32.const 1 table.copy $t0 $t0
  )

  ;; Tail call
  (func $tail_ops
    (return_call $ext_and_sat)
  )
  (func $tail_indirect_ops
    i32.const 0 return_call_indirect (type $mv)
  )
  (func $tail_indirect_table_ops
    i32.const 0 return_call_indirect $t0 (type $mv)
  )
)
