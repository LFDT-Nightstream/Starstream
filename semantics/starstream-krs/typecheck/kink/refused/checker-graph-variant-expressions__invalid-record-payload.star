enum Choice {
    Hit { data: i64 },
}

fn sample() -> Choice {
    Choice::Hit { other: 1 }
}
