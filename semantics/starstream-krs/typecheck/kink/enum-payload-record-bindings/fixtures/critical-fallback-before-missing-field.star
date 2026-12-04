struct Inner { flag: bool, value: i64 }
enum Choice { Item(Inner), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Inner { value }) = input else { return unknown; };
    value
}
