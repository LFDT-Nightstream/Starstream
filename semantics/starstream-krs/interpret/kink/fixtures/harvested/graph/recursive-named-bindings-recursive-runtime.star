abi Observation {
    event Value(value: i64);
}

enum Unary {
    Leaf(i64),
}

enum LeafRoot {
    Node(Unary),
}

enum Selection {
    Value(i64),
    Empty,
}

enum Container {
    Nest(Selection),
    OuterMiss,
}

fn increase(data: LeafRoot) -> i64 {
    let mut LeafRoot::Node(Unary::Leaf(value)): LeafRoot = data;
    value = value + 1;
    value
}

fn choose(data: Container) -> i64 {
    let Container::Nest(Selection::Value(value)) = data else {
        return 8;
    };
    value
}

test "Recursive named bindings" {
    emit Value(increase(LeafRoot::Node(Unary::Leaf(11))));
    emit Value(choose(Container::Nest(Selection::Value(19))));
    emit Value(choose(Container::Nest(Selection::Empty)));
    emit Value(choose(Container::OuterMiss));
}
