struct A {
    x: i64,
    y: bool,
}

struct B {
    y: bool,
    x: i64,
}

fn pick(c: bool, a: A, b: B) -> A {
    match c {
        true => { a },
        false => { b },
    }
}
