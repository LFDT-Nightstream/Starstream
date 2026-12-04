struct Child { data: i64, label: bool }
struct Reading { pair: (Child, i64) }
fn choose(reading: Reading) -> i64 {
    let Reading { pair: (Child { data: true, label: flag }, (left, right)) } = reading;
    42
}
