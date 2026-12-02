;; Invoking `"iface#func"` where `"iface"` is a function export rather than an instance (`lookup_comp_extern_inst_2`).

(component $c
  (core module $m (func (export "ok") (result i32) (i32.const 1)))
  (core instance $mi (instantiate $m))
  (alias core export $mi "ok" (core func $f))
  (func $lf (result u32) (canon lift (core func $f)))
  (export "ok" (func $lf))
)

(invoke $c "ok#foo")
