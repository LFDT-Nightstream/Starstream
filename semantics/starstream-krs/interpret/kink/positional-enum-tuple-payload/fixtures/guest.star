enum Packet {
    Data((i64, (bool, u8)), bool),
    Empty,
}

abi Observations { event Value(value: i64); }

fn choose(pub packet: Packet, fallback_value: i64) -> i64 {
    let pub mut Packet::Data((value, (true, 0x2a)), false): Packet = packet else {
        emit Value(99);
        return fallback_value;
    };
    value = value + 5;
    value
}

test "Anonymous tuple in positional enum payload" {
    let pub ready = disclose(Packet::Data((37, (true, 42)), false));
    let pub bad_inner = disclose(Packet::Data((37, (false, 42)), false));
    let pub bad_outer = disclose(Packet::Data((37, (true, 42)), true));
    let pub bad_radix = disclose(Packet::Data((37, (true, 43)), false));
    let pub missing = disclose(Packet::Empty);
    emit Value(choose(ready, -19));
    emit Value(choose(bad_inner, -19));
    emit Value(choose(bad_outer, -19));
    emit Value(choose(bad_radix, -19));
    emit Value(choose(missing, -19));
}
