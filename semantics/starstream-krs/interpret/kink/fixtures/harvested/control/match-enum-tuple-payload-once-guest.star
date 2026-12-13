enum Choice { Value((bool, bool)), Missing }

abi Observations { event Value(value: i64); }

fn observe_subject(choice: Choice) -> Choice {
    emit Value(99);
    choice
}

fn choose(choice: Choice) -> i64 {
    match observe_subject(choice) {
        Choice::Value((true, _)) => { 11 },
        Choice::Value((_, true)) => { 22 },
        Choice::Value((false, false)) => { 33 },
        _ => { 44 },
    }
}

test "Observe" {
    emit Value(choose(Choice::Value((false, true))));
    emit Value(choose(Choice::Missing));
}
