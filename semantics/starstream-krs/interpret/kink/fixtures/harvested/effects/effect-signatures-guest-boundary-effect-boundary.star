abi Effects {
    effect Ask(value: i64) -> i64;
}

script fn read_effect() -> i64 {
    let mut observed: i64 = 0;
    try {
        observed = raise Ask(11);
    } with Ask(value) {
        value + 3
    }
    observed
}
