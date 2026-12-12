struct Packet { count: u8, mode: (u8, u8) }
fn inspect(input: Packet) -> i64 { match input { Packet { count: 0x00Ab, mode: (0o0007, 0b0010) } => { 1 }, _ => { 0 }, } }