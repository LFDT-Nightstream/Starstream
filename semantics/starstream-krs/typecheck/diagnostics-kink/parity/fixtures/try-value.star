abi Actions {
    effect Pause();
}

fn probe() {
    try {
        true
    } with Pause() {}
}
