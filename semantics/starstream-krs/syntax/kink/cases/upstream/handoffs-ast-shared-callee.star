contract;

script fn work(value: i64) -> i64 {
    if (value < 0) {
        error;
    }
    value + 1
}
