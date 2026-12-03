abi Actions {
    effect Write(value: u32);
}

fn probe() {
    try {} with Write() {}
}
