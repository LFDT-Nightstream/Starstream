abi Effects {
    effect Act();
    event Log(value: i64);
}

test "Handler name after completion" {
    try {
        raise Act();
    } with Act() {
        let handler_only: i64 = 5;
        emit Log(handler_only);
    }
    emit Log(handler_only);
}
