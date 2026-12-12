abi Effects {
    effect A();
}

script fn run() -> i64 {
    let pub mut count = 0;
    try {
        raise A();
    } with A() {
        let private_rhs = 3;
        count = private_rhs;
    }
    count
}
