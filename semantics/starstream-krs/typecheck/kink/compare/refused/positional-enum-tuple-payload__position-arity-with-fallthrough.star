enum Packet { Data((i64, bool), bool), Empty }
fn choose(packet: i64, original: i64) -> i64 {
    let Packet::Data((value, true)) = packet else { (); };
    42
}
