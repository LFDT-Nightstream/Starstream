struct Reading {
    amount: i64,
}

abi Observer2_Box {
    effect Read2_Value(input: Reading) -> i64;
}

script fn run() {
    raise Read2_Value(Reading { amount: 7 });
}
