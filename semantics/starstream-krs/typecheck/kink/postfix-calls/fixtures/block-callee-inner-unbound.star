script fn run() -> i64 {
    ({
        let value: i64 = missing;
        error
    })()
}
