abi Effects { effect Reply(pub value: i64); }

script fn run(input: i64) {
    try { raise Reply(input); }
    with Reply(value) {
        let observed = disclose(value);
    }
}
