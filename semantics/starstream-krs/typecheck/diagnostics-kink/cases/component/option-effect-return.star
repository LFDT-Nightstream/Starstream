abi Events {
    effect Probe() -> Option<i64>;
}

script fn run() {
    raise Probe();
}
