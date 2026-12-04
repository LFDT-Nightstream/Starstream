struct Detail { marker: u8 }
struct Reading { first: Detail, second: Detail }
fn check(r: Reading) -> i64 {
    let Reading { first: Detail { marker }, second: Detail { marker } } = r else { return -1; };
    1
}
