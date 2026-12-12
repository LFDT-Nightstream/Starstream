abi Observer {
    effect Read(first: i64, second: i64);
}

fn check() {
    try {
        raise Read();
    } with Read(first, second) {
        first;
        second;
    }
}
