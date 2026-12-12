abi Observations { event Value(value: i64); }

fn extract(input: Option<i64>) -> i64 {
    match input {
        chosen => {
            match chosen {
                Option::Some(value) => { value },
                Option::None => { -7 },
            }
        },
    }
}

test "Observe" {
    emit Value(extract(Option::Some(43)));
    emit Value(extract(Option::None));
}
