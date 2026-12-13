abi Effects {
    effect Fetch() -> i64;
}

script fn run() -> i64 {
    let x = error;
    try {
        raise Fetch();
    } with Fetch() {
        x
    }
    ({ x })()
}
