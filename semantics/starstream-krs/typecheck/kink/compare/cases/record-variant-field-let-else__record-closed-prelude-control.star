contract;

enum State { Missing, Ready(i64) }
enum Wrong { Absent, Present(i64) }
struct Packet { payload: Option<i64>, marker: i64 }

fn inspect(packet: Packet) -> i64 {
    let Packet { payload: Option::Some(value), marker } = packet else { return -1; };
    value + marker
}
