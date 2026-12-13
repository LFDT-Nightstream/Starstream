struct Inner { opt: Option<i64>, flag: bool }
enum Choice { Item(Inner), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Inner { opt: Option::Some(value) }) = input else { return missing; };
    value
}
