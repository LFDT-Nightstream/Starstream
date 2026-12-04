enum Packet { Data((i64, bool), bool), Empty }
fn choose(packet: Packet, original: i64) -> i64 {
    let Packet::Data((value, true, _), _) = packet else { return 0; };
    42
}
