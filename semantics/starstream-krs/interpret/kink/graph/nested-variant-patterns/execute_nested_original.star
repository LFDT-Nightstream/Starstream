struct Ctx {
    x: i64,
}

enum Thing {
    Wow(Ctx),
    Who,
}

enum Foo {
    Bar(bool),
    Baz(i64),
    Thing(Thing),
}

fn match_foo(foo: Foo) -> i64 {
    match foo {
        Foo::Thing(Thing::Wow(ctx)) => {
            ctx.x
        },
        Foo::Bar(b) => {
            0
        },
        Foo::Baz(n) => {
            n
        },
        _ => {
            2
        },
    }
}

fn match_with_wildcard(foo: Foo) -> i64 {
    match foo {
        Foo::Bar(b) => {
            1
        },
        _ => {
            0
        },
    }
}

fn match_literal(x: i64) -> i64 {
    match x {
        42 => {
            1
        },
        _ => {
            0
        },
    }
}

enum Message {
    Ping,
    Point { x: i64, y: i64 },
}

fn match_point(msg: Message) -> i64 {
    match msg {
        Message::Point { x, y } => {
            x + y
        },
        _ => {
            0
        },
    }
}

script fn get_bar() {
    match_foo(Foo::Bar(true));
}

abi Observation { event Value(value: i64); }

test "Nested payload bindings and ordered alternatives" {
    emit Value(match_foo(Foo::Thing(Thing::Wow(Ctx { x: 17 }))));
    emit Value(match_foo(Foo::Thing(Thing::Who)));
    emit Value(match_foo(Foo::Bar(true)));
    emit Value(match_foo(Foo::Baz(25)));
    emit Value(match_with_wildcard(Foo::Bar(true)));
    emit Value(match_with_wildcard(Foo::Baz(25)));
    emit Value(match_point(Message::Point { x: 9, y: 10 }));
    emit Value(match_point(Message::Ping));
}
