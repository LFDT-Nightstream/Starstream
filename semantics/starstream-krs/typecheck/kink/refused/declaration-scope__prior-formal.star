struct Reading {
    amount: i64,
}

abi Observer {
    effect Read(input: Reading) -> Option<>;
}
