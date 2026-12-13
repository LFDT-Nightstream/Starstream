abi Observer2_Box {
    effect Read2_Value(enabled: bool, amount: i64) -> i64;
}

script fn run() {
    try {
        raise Read2_Value(true, false);
    } with Read2_Value(_, amount,) {
        amount
    }
}
