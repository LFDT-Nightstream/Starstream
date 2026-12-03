abi Effects {
    effect Act();
    event Log(value: i64);
}

test "Subject name in handler" {
    try {
        let subject_only: i64 = 5;
        raise Act();
    } with Act() {
        emit Log(subject_only);
    }
}
