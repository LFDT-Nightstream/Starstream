enum Choice { Value { data: i64, enabled: bool }, Empty }
enum Other { Blank }
fn choose(choice: Other) -> i64 {
    match choice {
        Choice::Value { data, enabled: _ } => { 1 },
        _ => { 2 },
    }
}
