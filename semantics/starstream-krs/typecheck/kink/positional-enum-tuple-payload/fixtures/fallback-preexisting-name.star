enum Packet { Data((i64, bool), bool), Empty }
fn choose(packet: Packet, original: i64) -> i64 {
    let Packet::Data((bound, true), _) = packet else { return original; };
    bound
}
