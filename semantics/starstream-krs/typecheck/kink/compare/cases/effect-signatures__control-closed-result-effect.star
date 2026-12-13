abi Effects { effect Probe() -> Result<i64, bool>; }
script fn run() { raise Probe(); }
