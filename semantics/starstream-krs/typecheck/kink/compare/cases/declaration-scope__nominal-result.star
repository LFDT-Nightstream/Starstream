struct Reading {
    amount: i64,
}

abi Observer {
    effect Read() -> Reading;
}
