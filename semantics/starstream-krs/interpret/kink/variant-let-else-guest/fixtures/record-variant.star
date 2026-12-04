enum Choice {
    Pick { discarded: i64, value: i64 },
    Missing,
}

fn choose(choice: Choice, fallback: i64) -> i64 {
    let Choice::Pick { value, discarded: _ } = choice else {
        return fallback;
    };
    value
}

abi Observations {
    event Value(value: i64);
}

test "Record variant let-else exits" {
    emit Value(choose(Choice::Pick { discarded: 99, value: 43 }, -7));
    emit Value(choose(Choice::Missing, -7));
}
