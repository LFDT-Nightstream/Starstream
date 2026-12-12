struct Detail { value: i64, enabled: bool }
struct Envelope { detail: Detail }

fn choose(input: Envelope) -> i64 {
    let Envelope { detail: Detail { value } } = input;
    value
}
