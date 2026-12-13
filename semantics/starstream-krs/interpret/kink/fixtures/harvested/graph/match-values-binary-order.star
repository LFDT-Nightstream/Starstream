abi Trace { event Mark(value: i64); }
fn mark(value: i64) -> i64 { emit Mark(value); value }
fn scrutinee() -> bool { emit Mark(2); true }
test "probe" { 
    let result: i64 = (match scrutinee() { true => { mark(8) }, false => { mark(9) }, }) + mark(3); emit Mark(result);
}