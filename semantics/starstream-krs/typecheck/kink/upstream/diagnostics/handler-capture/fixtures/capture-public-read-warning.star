abi Effects {
    effect A();
}

script fn run() -> i64 {
    let pub mut count = 0;
    try {
        raise A();
    } with A() {
        let _tmp = disclose(count);
        count = 3;
    }
    count
}
