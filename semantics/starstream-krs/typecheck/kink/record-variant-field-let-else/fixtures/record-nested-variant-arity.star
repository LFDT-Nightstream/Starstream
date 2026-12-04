contract;

enum State { Missing, Ready(i64) }
enum Wrong { Absent, Present(i64) }
struct Packet { payload: State, marker: i64 }

fn inspect(packet: Packet) -> i64 {
    let Packet { payload: State::Ready(value, extra), marker } = packet else { return -1; };
    value + marker
}
