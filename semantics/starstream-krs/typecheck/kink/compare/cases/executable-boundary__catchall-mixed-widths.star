fn choose() -> i64 {
    match (Option::None) {
        empty => {
            let pair = (empty, empty);
            let mixed: (Option<bool>, Option<i64>) = pair;
            let i64s: (Option<i64>, Option<i64>) = pair;
            1
        },
    }
}

abi Observations { event Value(value: i64); }

test "Observe" {
    emit Value(choose());
}
