contract;

enum State { Missing, Ready(i64) }
enum Envelope { Empty, Inner(State) }
struct Packet { payload: Envelope, marker: i64 }

fn inspect(packet: Packet) -> i64 {
    let Packet { payload: Envelope::Inner(State::Ready(value)), marker } = packet else { return -1; };
    value + marker
}
