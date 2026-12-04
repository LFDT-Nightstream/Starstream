enum Positional { Value((bool, bool)), Missing }
enum Named { Value { left: (bool, bool), right: (i64, bool) }, Missing }

abi Observations { event Value(value: i64); }

fn positional(choice: Positional) -> i64 {
    match choice {
        Positional::Value((true, _)) => { 11 },
        Positional::Value((_, true)) => { 22 },
        Positional::Value((false, false)) => { 33 },
        Positional::Missing => { 44 },
    }
}

fn named(choice: Named) -> i64 {
    match choice {
        Named::Value { right: (value, false), left: (true, _) } => { value },
        Named::Value { left: (_, true), right: (value, _) } => { value + 10 },
        Named::Value { left: (_, _), right: (_, _) } => { 33 },
        Named::Missing => { 44 },
    }
}

test "Observe" {
    emit Value(positional(Positional::Value((true, true))));
    emit Value(positional(Positional::Value((false, true))));
    emit Value(positional(Positional::Value((false, false))));
    emit Value(positional(Positional::Missing));
    emit Value(named(Named::Value { left: (true, true), right: (100, false) }));
    emit Value(named(Named::Value { left: (true, true), right: (100, true) }));
    emit Value(named(Named::Value { left: (false, false), right: (100, false) }));
    emit Value(named(Named::Missing));
}
