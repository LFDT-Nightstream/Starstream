(module $mvp_int_ops
  (func $i32_ops (param $a i32) (param $b i32) (result i32)
    local.get $a i32.eqz drop
    local.get $a local.get $b i32.eq drop
    local.get $a local.get $b i32.ne drop
    local.get $a local.get $b i32.lt_s drop
    local.get $a local.get $b i32.lt_u drop
    local.get $a local.get $b i32.gt_s drop
    local.get $a local.get $b i32.gt_u drop
    local.get $a local.get $b i32.le_s drop
    local.get $a local.get $b i32.le_u drop
    local.get $a local.get $b i32.ge_s drop
    local.get $a local.get $b i32.ge_u drop
    local.get $a i32.clz drop
    local.get $a i32.ctz drop
    local.get $a i32.popcnt drop
    local.get $a local.get $b i32.add drop
    local.get $a local.get $b i32.sub drop
    local.get $a local.get $b i32.mul drop
    local.get $a local.get $b i32.div_s drop
    local.get $a local.get $b i32.div_u drop
    local.get $a local.get $b i32.rem_s drop
    local.get $a local.get $b i32.rem_u drop
    local.get $a local.get $b i32.and drop
    local.get $a local.get $b i32.or drop
    local.get $a local.get $b i32.xor drop
    local.get $a local.get $b i32.shl drop
    local.get $a local.get $b i32.shr_s drop
    local.get $a local.get $b i32.shr_u drop
    local.get $a local.get $b i32.rotl drop
    (i32.rotr (local.get $a) (local.get $b))
  )
  (func $i64_ops (param $a i64) (param $b i64) (result i64)
    local.get $a i64.eqz drop
    local.get $a local.get $b i64.eq drop
    local.get $a local.get $b i64.ne drop
    local.get $a local.get $b i64.lt_s drop
    local.get $a local.get $b i64.lt_u drop
    local.get $a local.get $b i64.gt_s drop
    local.get $a local.get $b i64.gt_u drop
    local.get $a local.get $b i64.le_s drop
    local.get $a local.get $b i64.le_u drop
    local.get $a local.get $b i64.ge_s drop
    local.get $a local.get $b i64.ge_u drop
    local.get $a i64.clz drop
    local.get $a i64.ctz drop
    local.get $a i64.popcnt drop
    local.get $a local.get $b i64.add drop
    local.get $a local.get $b i64.sub drop
    local.get $a local.get $b i64.mul drop
    local.get $a local.get $b i64.div_s drop
    local.get $a local.get $b i64.div_u drop
    local.get $a local.get $b i64.rem_s drop
    local.get $a local.get $b i64.rem_u drop
    local.get $a local.get $b i64.and drop
    local.get $a local.get $b i64.or drop
    local.get $a local.get $b i64.xor drop
    local.get $a local.get $b i64.shl drop
    local.get $a local.get $b i64.shr_s drop
    local.get $a local.get $b i64.shr_u drop
    local.get $a local.get $b i64.rotl drop
    (i64.rotr (local.get $a) (local.get $b))
  )
)
