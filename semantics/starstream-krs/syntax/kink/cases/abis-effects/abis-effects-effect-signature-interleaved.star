
abi effect {
    event event(pub count: u32, flag: bool);
    effect effect(input: pkg::Item<u64>, ready: bool) -> pkg::Output<u32>;
    fn record(input: (u32, bool)) -> u64;
    effect done();
}
