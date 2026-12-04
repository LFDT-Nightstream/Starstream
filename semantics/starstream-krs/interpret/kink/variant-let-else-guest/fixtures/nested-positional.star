enum Inner {
    Value(i64),
    Skip,
}

enum Choice {
    Pick(Inner),
    Missing,
}

fn choose(choice: Choice) -> i64 {
    let Choice::Pick(Inner::Value(value)) = choice else {
        return -51;
    };
    value
}

abi Observations {
    event Value(value: i64);
}

test "Nested positional let-else exits" {
    emit Value(choose(Choice::Pick(Inner::Value(77))));
    emit Value(choose(Choice::Pick(Inner::Skip)));
    emit Value(choose(Choice::Missing));
}
