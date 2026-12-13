enum State {
    Missing,
    Ready(i64),
}

struct Packet {
    payload: State,
    marker: i64,
}

fn choose(packet: Packet, fallback_value: i64) -> i64 {
    let Packet { payload: State::Ready(value), marker }: Packet = packet else {
        return fallback_value;
    };
    value + marker
}

abi Observations { event Value(value: i64); }

test "Record enum field fallback" {
    let ready = Packet { payload: State::Ready(37), marker: 5 };
    let missing = Packet { payload: State::Missing, marker: 999 };
    emit Value(disclose(choose(ready, -19)));
    emit Value(disclose(choose(missing, -19)));
}
