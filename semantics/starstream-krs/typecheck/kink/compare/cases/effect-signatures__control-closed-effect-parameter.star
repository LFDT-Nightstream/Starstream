abi Effects { effect Probe(value: Option<i64>); }
script fn run() { raise Probe(Option::Some(1)); }
