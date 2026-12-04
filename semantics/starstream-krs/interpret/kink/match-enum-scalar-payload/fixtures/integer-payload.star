enum Reading {
    Positional(u8),
    Named { value: u8 },
    Missing,
}

abi Observations { event Value(value: i64); }

fn observe(subject: Reading) -> Reading {
    emit Value(99);
    subject
}

fn choose(subject: Reading) -> i64 {
    match observe(subject) {
        Reading::Positional(0x2a) => { 10 },
        Reading::Positional(43) => { 20 },
        Reading::Positional(_) => { 30 },
        Reading::Named { value: 42 } => { 40 },
        Reading::Named { value: 0x2b } => { 50 },
        Reading::Named { value: _ } => { 60 },
        Reading::Missing => { 70 },
    }
}

test "Observe" {
    emit Value(choose(Reading::Positional(42)));
    emit Value(choose(Reading::Positional(43)));
    emit Value(choose(Reading::Positional(44)));
    emit Value(choose(Reading::Named { value: 42 }));
    emit Value(choose(Reading::Named { value: 43 }));
    emit Value(choose(Reading::Named { value: 44 }));
    emit Value(choose(Reading::Missing));
}
