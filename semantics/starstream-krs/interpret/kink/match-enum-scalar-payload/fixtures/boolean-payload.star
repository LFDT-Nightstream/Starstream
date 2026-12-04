enum Positional { Value(bool), Empty }
enum Named { Value { flag: bool }, Empty }
abi Observations { event Value(value: i64); }
fn positional(value: Positional) -> i64 {
    match value {
        Positional::Value(true) => { 10 },
        Positional::Value(false) => { 20 },
        Positional::Empty => { 30 },
    }
}
fn named(value: Named) -> i64 {
    match value {
        Named::Value { flag: true } => { 40 },
        Named::Value { flag: false } => { 50 },
        Named::Empty => { 60 },
    }
}
test "Observe" {
    emit Value(positional(Positional::Value(true)));
    emit Value(positional(Positional::Value(false)));
    emit Value(positional(Positional::Empty));
    emit Value(named(Named::Value { flag: true }));
    emit Value(named(Named::Value { flag: false }));
    emit Value(named(Named::Empty));
}
