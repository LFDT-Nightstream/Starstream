fn inc(value: i64) -> i64 { value + 1 }
fn choose() -> bool { error }
fn observed() -> i64 { (if (choose()) { inc } else { inc })(3) }
abi Observations { event Value(value: i64); }
test "Computed call head" { emit Value(observed()); }
