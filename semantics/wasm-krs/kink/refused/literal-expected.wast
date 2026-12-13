(module (func (export "f") (result i64) i64.const 0))
(assert_return (invoke "f") (i64.const 18446744073709551616))
