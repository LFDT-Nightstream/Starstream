script fn run() -> i64 {
    ({ if (true) { error } else { error } })()
}
