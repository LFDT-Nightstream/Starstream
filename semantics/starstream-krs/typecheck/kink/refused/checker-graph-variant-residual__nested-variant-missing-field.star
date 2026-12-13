enum Detail { Data { value: i64, enabled: bool }, Empty }
enum Envelope { Item(Detail), Empty }

fn choose(input: Envelope) -> i64 {
    match input {
        Envelope::Item(Detail::Data { value }) => { value },
        _ => { 0 },
    }
}
