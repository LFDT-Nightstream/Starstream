abi Effects {
    effect A();
}

script fn run() -> i64 {
    let count: i64 = 0;
    try {
        raise A();
    } with A() {
        count = 3;
    }
    count
}
