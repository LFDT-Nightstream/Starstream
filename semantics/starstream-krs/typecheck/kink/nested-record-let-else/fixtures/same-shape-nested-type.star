struct Detail { marker: u8 }
struct Other { marker: u8 }
struct Reading { detail: Detail }
fn check(r: Reading) -> i64 {
    let Reading { detail: Other { marker } } = r else { return -1; };
    1
}
