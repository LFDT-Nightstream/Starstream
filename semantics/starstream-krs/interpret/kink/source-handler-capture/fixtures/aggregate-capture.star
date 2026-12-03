abi Effects {
    effect Get() -> i64;
}

script fn run() {
    let payload = (7, true);
    try {
        let _result = raise Get();
    } with Get() {
        let _copy = payload;
        7
    }
}
