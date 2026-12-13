fn ordinary_discard() {
    1;
    2;
}

fn terminal_yield() {
    yield();
}

fn initializer_yield() {
    let _ = yield();
    1;
}
