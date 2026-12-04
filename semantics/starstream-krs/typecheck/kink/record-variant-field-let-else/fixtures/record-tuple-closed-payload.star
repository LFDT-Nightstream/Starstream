contract;

enum State { Missing, Ready(i64) }
enum Wrong { Absent, Present(i64) }
struct Packet { payload: (State, bool), marker: i64 }

fn inspect(packet: Packet) -> i64 {
    let Packet { payload: (State::Ready(value), true), marker } = packet else { return -1; };
    value + marker
}
