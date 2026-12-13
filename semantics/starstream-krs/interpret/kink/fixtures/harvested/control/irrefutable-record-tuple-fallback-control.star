struct Reading {
    data: (i64, bool),
    offset: i64,
}

fn choose(pub reading: Reading) -> i64 {
    let pub mut Reading { offset, data: (value, true,) }: Reading = reading else {
        return -19;
    };
    value = value + offset;
    value
}

abi Observations { event Value(value: i64); }

test "Anonymous tuple in record field" {
    let pub ready = Reading { data: (37, true), offset: 5 };
    let pub absent = Reading { data: (92, false), offset: 5 };
    emit Value(choose(ready));
    emit Value(choose(absent));
}
