enum Choice { Value(i64, bool), Empty }
enum Other { Blank }
fn choose(choice: Other) -> i64 {
    match choice {
        Choice::Value(data, _) => { 1 },
        _ => { 2 },
    }
}
