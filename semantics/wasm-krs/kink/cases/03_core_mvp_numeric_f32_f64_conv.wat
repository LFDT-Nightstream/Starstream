(module $mvp_float_conv
  (func $f32_ops (param $a f32) (param $b f32) (result f32)
    local.get $a local.get $b f32.eq drop
    local.get $a local.get $b f32.ne drop
    local.get $a local.get $b f32.lt drop
    local.get $a local.get $b f32.gt drop
    local.get $a local.get $b f32.le drop
    local.get $a local.get $b f32.ge drop
    local.get $a f32.abs drop
    local.get $a f32.neg drop
    local.get $a f32.ceil drop
    local.get $a f32.floor drop
    local.get $a f32.trunc drop
    local.get $a f32.nearest drop
    local.get $a f32.sqrt drop
    local.get $a local.get $b f32.add drop
    local.get $a local.get $b f32.sub drop
    local.get $a local.get $b f32.mul drop
    local.get $a local.get $b f32.div drop
    local.get $a local.get $b f32.min drop
    local.get $a local.get $b f32.max drop
    (f32.copysign (local.get $a) (local.get $b))
  )
  (func $f64_ops (param $a f64) (param $b f64) (result f64)
    local.get $a local.get $b f64.eq drop
    local.get $a local.get $b f64.ne drop
    local.get $a local.get $b f64.lt drop
    local.get $a local.get $b f64.gt drop
    local.get $a local.get $b f64.le drop
    local.get $a local.get $b f64.ge drop
    local.get $a f64.abs drop
    local.get $a f64.neg drop
    local.get $a f64.ceil drop
    local.get $a f64.floor drop
    local.get $a f64.trunc drop
    local.get $a f64.nearest drop
    local.get $a f64.sqrt drop
    local.get $a local.get $b f64.add drop
    local.get $a local.get $b f64.sub drop
    local.get $a local.get $b f64.mul drop
    local.get $a local.get $b f64.div drop
    local.get $a local.get $b f64.min drop
    local.get $a local.get $b f64.max drop
    (f64.copysign (local.get $a) (local.get $b))
  )
  (func $conversions
    i64.const 0 i32.wrap_i64 drop
    f32.const 1.5 i32.trunc_f32_s drop
    f32.const 1.5 i32.trunc_f32_u drop
    f64.const 1.5 i32.trunc_f64_s drop
    f64.const 1.5 i32.trunc_f64_u drop
    i32.const 1 i64.extend_i32_s drop
    i32.const 1 i64.extend_i32_u drop
    f32.const 1.5 i64.trunc_f32_s drop
    f32.const 1.5 i64.trunc_f32_u drop
    f64.const 1.5 i64.trunc_f64_s drop
    f64.const 1.5 i64.trunc_f64_u drop
    i32.const 1 f32.convert_i32_s drop
    i32.const 1 f32.convert_i32_u drop
    i64.const 1 f32.convert_i64_s drop
    i64.const 1 f32.convert_i64_u drop
    f64.const 1.0 f32.demote_f64 drop
    i32.const 1 f64.convert_i32_s drop
    i32.const 1 f64.convert_i32_u drop
    i64.const 1 f64.convert_i64_s drop
    i64.const 1 f64.convert_i64_u drop
    f32.const 1.0 f64.promote_f32 drop
    f32.const 1.0 i32.reinterpret_f32 drop
    f64.const 1.0 i64.reinterpret_f64 drop
    i32.const 1 f32.reinterpret_i32 drop
    i64.const 1 f64.reinterpret_i64 drop
  )
)
