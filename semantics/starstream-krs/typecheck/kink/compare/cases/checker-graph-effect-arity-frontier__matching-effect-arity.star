abi Observer {
    effect Read(first: i64, second: i64);
}

fn check() {
    try {
        raise Read(1, 2);
    } with Read(first, second) {
        first;
        second;
    }
}
