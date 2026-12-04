struct Detail { marker: u8 }
fn check(d: Detail) -> i64 {
    let Detail { marker: 0x100 } = d else { return -1; };
    1
}
