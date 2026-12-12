abi Observer {
    event Before(value: i64);
    effect Broken(input: Missing);
    event After();
}
