enum State {
    Missing,
    Ready(i64),
}

enum Envelope {
    Empty,
    Inner(State),
}

struct Packet {
    payload: Envelope,
    marker: i64,
}

fn inspect(packet: Packet) -> i64 {
    let Packet { payload: Envelope::Inner(State::Ready(value)), marker } = packet else {
        return -23;
    };
    value + marker
}

abi Observations { event Value(value: i64); }

test "Record nested variant fallback" {
    let ready = Packet { payload: Envelope::Inner(State::Ready(37)), marker: 5 };
    let inner_missing = Packet { payload: Envelope::Inner(State::Missing), marker: 999 };
    let outer_missing = Packet { payload: Envelope::Empty, marker: 333 };
    emit Value(disclose(inspect(ready)));
    emit Value(disclose(inspect(inner_missing)));
    emit Value(disclose(inspect(outer_missing)));
}
