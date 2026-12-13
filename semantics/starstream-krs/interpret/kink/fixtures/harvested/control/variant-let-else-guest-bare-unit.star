enum Choice {
    Missing,
    Pick(i64),
}

fn choose(choice: Choice, before: i64) -> i64 {
    let local = before;
    let Choice::Missing = choice else {
        return local;
    };
    let result = 101;
    result
}

abi Observations {
    event Value(value: i64);
}

test "Bare unit let-else exits" {
    emit Value(choose(Choice::Missing, 17));
    emit Value(choose(Choice::Pick(303), 17));
}
