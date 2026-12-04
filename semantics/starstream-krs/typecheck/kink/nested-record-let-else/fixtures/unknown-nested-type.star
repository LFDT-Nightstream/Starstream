struct Detail { marker: u8 }
struct Reading { detail: Detail }
fn check(r: Reading) -> i64 {
    let Reading { detail: Missing { marker } } = r else { return -1; };
    1
}
