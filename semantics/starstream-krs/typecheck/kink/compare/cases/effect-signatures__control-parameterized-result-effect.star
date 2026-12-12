abi Effects { effect Probe(value: i64) -> Option<i64>; }
script fn run() { raise Probe(1); }
