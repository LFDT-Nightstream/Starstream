abi Actions {
    effect Read() -> u32;
}

fn probe() {
    try {} with Read() {
        return;
    }
}
