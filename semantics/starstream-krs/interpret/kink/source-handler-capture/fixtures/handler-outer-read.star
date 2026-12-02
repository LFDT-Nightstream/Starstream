abi Foo {
    effect Get() -> u32;
    event Log(value: u32);
}

test "Capture" {
    let value: u32 = 7;
    try {
        emit Log(raise Get());
    } with Get() {
        value
    }
}
