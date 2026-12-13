abi Foo {
    effect Hello();
}

fn branches(flag: bool) -> i64 {
    if (flag) {
        return 1;
    } else {
        return 2;
    };
}

fn handled() -> i64 {
    try {
        return 1;
    } with Hello() { }
}
