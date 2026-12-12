enum Positional { Value(((i64, ()), bool)) }
enum Named { Value { payload: ((i64, ()), bool), sibling: () } }

abi Observations { event Value(value: i64); }

fn positional(pub choice: Positional) -> i64 {
    let pub mut Positional::Value(((value, ()), _)): Positional = choice;
    value = value + 1;
    value
}

fn named(choice: Named) -> i64 {
    let Named::Value { sibling: _, payload: ((value, ()), _) } = choice;
    value
}

test "Observe" {
    emit Value(positional(disclose(Positional::Value(((41, ()), true)))));
    emit Value(named(Named::Value { payload: ((43, ()), true), sibling: () }));
}
