abi Observer {
    event Before(value: i64);
    effect Broken(input: i64);
    event After();
}
