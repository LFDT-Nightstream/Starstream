fn adjacent(x: i64) {
    consume(((x), 1));
}

fn padded(x: i64) {
    consume((x, 1)  ) ;
}

fn method(x: i64) {
    x.check(1);
}

fn yielded() {
    yield(MyAbi);
    return;
}

fn signed(x: i64) -> i64 {
    x * -1
}
