abi Effects {
    effect Tick();
}

script fn run(flag: bool) {
    let mut count: i64 = 0;
    try {
        raise Tick();
    } with Tick() {
        let (true, value) = (flag, 1) else {
            count = count + 1;
            while (false) {}
            return;
        };
        count = count + value;
    }
}
