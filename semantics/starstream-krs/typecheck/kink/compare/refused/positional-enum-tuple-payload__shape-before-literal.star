enum Packet { Data((i64, bool), bool), Empty }
fn choose(packet: Packet, original: i64) -> i64 {
    let Packet::Data((value, (_, _)), 42) = packet else { return 0; };
    42
}
