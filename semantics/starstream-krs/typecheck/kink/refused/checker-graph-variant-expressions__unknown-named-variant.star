enum Choice {
    Hit { data: i64 },
}

fn sample() -> Choice {
    Choice::Absent { data: 1 }
}
