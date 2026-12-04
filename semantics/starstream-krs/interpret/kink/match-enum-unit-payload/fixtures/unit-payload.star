enum Positional { Value((), bool), Empty }
enum Named { Value { only: (), result: i64 }, Empty }

abi Observations { event Value(value: i64); }

fn observe(value: Positional) -> Positional {
    emit Value(99);
    value
}

fn positional(value: Positional) -> i64 {
    match observe(value) {
        Positional::Value((), true) => { 10 },
        Positional::Value(_, false) => { 20 },
        Positional::Empty => { 30 },
    }
}

fn named(value: Named) -> i64 {
    match value {
        Named::Value { result, only: () } => { result },
        Named::Empty => { 60 },
    }
}

test "Observe" {
    emit Value(positional(Positional::Value((), true)));
    emit Value(positional(Positional::Value((), false)));
    emit Value(positional(Positional::Empty));
    emit Value(named(Named::Value { only: (), result: 50 }));
    emit Value(named(Named::Empty));
}
