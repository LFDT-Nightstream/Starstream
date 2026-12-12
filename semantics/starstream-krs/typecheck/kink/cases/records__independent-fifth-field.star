struct Flags {
    a: bool,
    b: bool,
    c: bool,
    d: bool,
    e: bool,
}

script fn check(x: i64) -> bool {
    let flags = Flags { a: true, b: true, c: true, d: true, e: x == x };
    let ok = true == false;
    flags.e && ok
}
