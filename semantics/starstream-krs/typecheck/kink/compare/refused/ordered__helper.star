struct MissingField { item: Missing }
abi Broken { fn get() -> Missing; }
fn after() -> i64 { 2 }
