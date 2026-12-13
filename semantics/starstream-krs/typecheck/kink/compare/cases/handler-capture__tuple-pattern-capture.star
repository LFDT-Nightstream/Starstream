abi Effects {
    effect Fetch() -> i64;
}

script fn run() -> i64 {
    let (count, _) = (1, 2);
    try {
        raise Fetch();
    } with Fetch() {
        count
    }
    count
}
