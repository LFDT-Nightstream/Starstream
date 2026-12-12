enum State {
    Ready(i64),
}

struct Packet {
    payload: State,
    marker: i64,
}

fn inspect(packet: Packet) -> i64 {
    let Packet { payload: State::Ready(value), marker } = packet;
    value + marker
}

abi Observations { event Value(value: i64); }

test "Record single variant binding" {
    let packet = Packet { payload: State::Ready(37), marker: 5 };
    emit Value(disclose(inspect(packet)));
}
