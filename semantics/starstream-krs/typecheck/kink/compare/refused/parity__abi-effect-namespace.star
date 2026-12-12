abi Actions {
    effect Pause();
}

fn probe() {
    raise Actions::Pause();
}
