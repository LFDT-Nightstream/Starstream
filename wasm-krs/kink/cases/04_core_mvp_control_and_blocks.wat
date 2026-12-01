(module $mvp_control
  (type $sig (func (param i32) (result i32)))
  (global $g (mut i32) (i32.const 0))
  (table 1 funcref)
  (func $callee (type $sig)
    local.get 0
  )
  (func $control_all (param $x i32) (result i32)
    (local $l i32)
    (local i32 i64)
    nop
    local.get $x
    local.set $l
    local.get $l
    local.tee $l
    global.set $g
    global.get $g
    i32.const 1
    i32.const 2
    select
    drop

    ;; Linear block/loop/if variants
    block
      br 0
    end
    block $b1 (result i32)
      i32.const 1
      br $b1
    end
    drop
    block $b2
      nop
    end $b2

    loop
      br 0
    end
    loop $l1
      i32.const 0
      br_if $l1
    end
    loop $l2
      nop
    end $l2

    i32.const 1
    if
      nop
    end
    i32.const 1
    if $i1
      nop
    end
    i32.const 1
    if $i2
      nop
    end $i2
    i32.const 1
    if (result i32)
      i32.const 1
    else
      i32.const 2
    end
    drop
    i32.const 1
    if $i3
      nop
    else
      nop
    end
    i32.const 1
    if $i4
      nop
    else $i4
      nop
    end
    i32.const 1
    if $i5
      nop
    else
      nop
    end $i5
    i32.const 1
    if $i6
      nop
    else $i6
      nop
    end $i6

    ;; Folded block/loop/if variants
    (block (nop))
    (block $fb (result i32) (i32.const 7))
    drop
    (loop (nop))
    (loop $fl (br_if $fl (i32.const 0)))
    (if (i32.const 1) (then (nop)))
    (if $fi (i32.const 1) (then (nop)))
    (if (result i32) (i32.const 1) (then (i32.const 10)) (else (i32.const 20)))
    drop
    (if $fi2 (result i32) (i32.const 1) (then (i32.const 10)) (else (i32.const 20)))
    drop

    ;; br_table, call, call_indirect, return, unreachable
    block $t0
      block $t1
        i32.const 0
        br_table $t0 $t1 0
      end
    end
    i32.const 5
    call $callee
    i32.const 0
    call_indirect (type $sig)
    return
    unreachable
  )
)
