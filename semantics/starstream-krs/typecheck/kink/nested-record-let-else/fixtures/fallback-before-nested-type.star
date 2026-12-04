struct Detail { marker: u8 }
struct Other { label: bool }
struct Reading { detail: Detail }
fn check(r: Reading) -> i64 {
    let Reading { detail: Other { label } } = r else { 0; };
    1
}
