abi Observer {
    effect Read(value: i64);
}

fn check() {
    try {
        true;
    } with Read(_) {}
}
