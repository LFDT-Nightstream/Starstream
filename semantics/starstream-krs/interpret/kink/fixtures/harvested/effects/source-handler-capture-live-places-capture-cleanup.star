abi Effects {
    effect A();
}

script fn return_early() -> i64 {
    let mut count: i64 = 0;
    try {
        raise A();
        raise A();
        return count;
    } with A() {
        count = count + 1;
    }
    0
}

script fn trap_in_handler() {
    let mut count: i64 = 0;
    try {
        raise A();
    } with A() {
        count = 5;
        error;
    }
}
