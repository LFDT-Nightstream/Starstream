abi Effects {
    effect Probe() -> Option<i64>;
    event Read(value: i64);
}

script fn run() {
    try {
        let value = raise Probe();
        match value {
            Option::Some(number) => { emit Read(number); },
            Option::None => { emit Read(0); },
        };
    } with Probe() { Option::Some(42) }
}
