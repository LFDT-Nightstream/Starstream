fn side() {}
fn probe(flag: bool) -> u64 { let x: u64 = if (flag) { side(1); 100 } else { 0 }; x }
