enum Choice {
    Pick { discarded: i64, value: i64 },
    Missing,
}

fn choose(choice: Choice, value: bool) -> i64 {
    let Choice::Pick { value, discarded: _ } = choice else {
        return if (value) { 11 } else { 29 };
    };
    value
}

abi Observations {
    event Value(value: i64);
}

test "Record variant let-else exits" {
    emit Value(choose(Choice::Pick { discarded: 99, value: 43 }, true));
    emit Value(choose(Choice::Missing, true));
}
