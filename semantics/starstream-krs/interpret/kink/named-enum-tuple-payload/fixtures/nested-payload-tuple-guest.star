enum Reading { Data { data: ((i64, u8), bool) }, Missing }

fn choose(reading: Reading) -> i64 {
    let Reading::Data { data: ((value, 0b10), false) } = reading else {
        return -27;
    };
    value
}

abi Observations { event Value(value: i64); }

test "Nested anonymous tuples in named variant payload" {
    emit Value(choose(Reading::Data { data: ((42, 2), false) }));
    emit Value(choose(Reading::Data { data: ((42, 3), false) }));
    emit Value(choose(Reading::Data { data: ((42, 2), true) }));
    emit Value(choose(Reading::Missing));
}
