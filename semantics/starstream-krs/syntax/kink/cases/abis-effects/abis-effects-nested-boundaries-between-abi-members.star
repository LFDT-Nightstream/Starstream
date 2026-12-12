abi Effects { event Open(pub ready: bool); // next
    effect Reply(pub payload: pkg::Pair<(i64, bool)>, count: u64,) -> pkg::Answer<i64>; fn clear(x: i64); }