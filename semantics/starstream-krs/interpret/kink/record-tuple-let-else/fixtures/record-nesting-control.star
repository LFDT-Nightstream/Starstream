struct Detail { value: i64, marker: u8 }
struct Reading { ready: bool, detail: Detail }
struct Envelope { reading: Reading, offset: i64 }

fn choose(pub envelope: Envelope) -> i64 {
    let pub mut Envelope {
        offset,
        reading: Reading { detail: Detail { marker: 0b10, value }, ready: true },
    }: Envelope = envelope else {
        return -31;
    };
    value = value + offset;
    value
}

abi Observations { event Value(value: i64); }

test "Nested ordinary record fields" {
    let pub valid = Envelope { reading: Reading { ready: true, detail: Detail { value: 37, marker: 2 } }, offset: 5 };
    let pub wrong_marker = Envelope { reading: Reading { ready: true, detail: Detail { value: 39, marker: 1 } }, offset: 5 };
    let pub wrong_ready = Envelope { reading: Reading { ready: false, detail: Detail { value: 39, marker: 2 } }, offset: 5 };
    emit Value(choose(valid));
    emit Value(choose(wrong_marker));
    emit Value(choose(wrong_ready));
}
