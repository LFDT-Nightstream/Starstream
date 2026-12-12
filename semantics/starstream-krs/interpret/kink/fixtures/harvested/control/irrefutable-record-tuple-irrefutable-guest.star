struct Detail { value: i64, ready: bool }
struct Reading { pair: ((i64, Detail), bool) }

fn read(pub reading: Reading) -> i64 {
    let pub mut Reading { pair: ((offset, Detail { value, ready: _ }), _,) } = reading;
    value = value + offset;
    value
}

abi Observations { event Value(value: i64); }

test "Irrefutable tuple field bindings" {
    let pub first = Reading { pair: ((5, Detail { value: 37, ready: false }), true) };
    let pub second = Reading { pair: ((-4, Detail { value: 21, ready: true }), false) };
    emit Value(read(first));
    emit Value(read(second));
}
