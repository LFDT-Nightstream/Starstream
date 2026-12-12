abi Observer {
    effect Read(input: Reading) -> Option<>;
}

struct Reading {
    amount: i64,
}
