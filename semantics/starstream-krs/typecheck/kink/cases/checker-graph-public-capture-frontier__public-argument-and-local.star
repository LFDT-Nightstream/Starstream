abi Hooks {
    effect Read() -> i64;
}

fn choose(pub input: i64) {
    let pub retained = input + 1;
    try {
        let _ = raise Read();
    } with Read() {
        input + retained
    }
}
