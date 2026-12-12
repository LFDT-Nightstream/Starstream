abi Effects {
    effect A(input: i64);
    effect B();
}

script fn run() -> i64 {
    let mut count: i64 = 0;
    try {
        raise A(7);
    } with A(input) {
        try {
            raise B();
        } with B() {
            count = input;
        }
    }
    count
}
