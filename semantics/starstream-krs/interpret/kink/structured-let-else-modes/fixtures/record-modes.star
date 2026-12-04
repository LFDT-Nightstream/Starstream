struct Reading {
    value: i64,
    ready: bool,
}

fn annotated(reading: Reading) -> i64 {
    let Reading { ready: true, value }: Reading = reading else {
        return -17;
    };
    value
}

fn public_mutable(pub reading: Reading) -> i64 {
    let pub mut Reading { ready: true, value }: Reading = reading else {
        return -23;
    };
    value = value + 5;
    value
}

abi Observations {
    event Value(value: i64);
}

test "Ordinary record let-else modes" {
    emit Value(annotated(Reading { value: 42, ready: true }));
    emit Value(annotated(Reading { value: 88, ready: false }));
    let pub ready = Reading { value: 37, ready: true };
    let pub unready = Reading { value: 99, ready: false };
    emit Value(public_mutable(ready));
    emit Value(public_mutable(unready));
}
