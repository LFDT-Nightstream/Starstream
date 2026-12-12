abi Hooks {
    event Notice(value: i64);
    effect Read(value: i64);
}

script fn run() {
    raise Read(missing, 0);
}
