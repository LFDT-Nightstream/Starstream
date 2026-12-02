abi Trace { event Mark(value: i64); }
fn mark(value: i64) -> i64 { emit Mark(value); value }
fn scrutinee() -> bool { emit Mark(2); true }
test "probe" { 
    let result: i64 = mark(1) + (match scrutinee() { true => { mark(8) }, false => { mark(9) }, }); emit Mark(result);
}