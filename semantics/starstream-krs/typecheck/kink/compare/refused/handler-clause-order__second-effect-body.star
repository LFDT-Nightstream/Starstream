abi Hooks {
    effect Read(value: i64);
    effect Collect(value: i64);
    event Notice(value: i64);
}

script fn run() {
    try {} with Read(_) {} with Collect(_) {
        let _ = !42;
    }
}
