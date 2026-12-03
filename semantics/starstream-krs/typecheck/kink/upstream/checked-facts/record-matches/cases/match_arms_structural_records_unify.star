struct A {
    x: i64,
    y: bool,
}

struct B {
    x: i64,
    y: bool,
}

fn pick(c: bool, a: A, b: B) -> A {
    match c {
        true => { a },
        false => { b },
    }
}
