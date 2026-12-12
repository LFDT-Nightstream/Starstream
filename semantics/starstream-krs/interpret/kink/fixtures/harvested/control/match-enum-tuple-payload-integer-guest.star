enum Choice { Value((u8, bool)), Missing }

abi Observations { event Value(value: i64); }

fn choose(choice: Choice) -> i64 {
    match choice {
        Choice::Value((0x2a, true)) => { 11 },
        Choice::Value((42, false)) => { 22 },
        Choice::Value((_, _)) => { 33 },
        Choice::Missing => { 44 },
    }
}

test "Observe" {
    emit Value(choose(Choice::Value((42, true))));
    emit Value(choose(Choice::Value((42, false))));
    emit Value(choose(Choice::Value((43, false))));
    emit Value(choose(Choice::Missing));
}
