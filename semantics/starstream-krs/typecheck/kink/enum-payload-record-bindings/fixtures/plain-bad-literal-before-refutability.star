struct Inner { flag: bool, value: i64 }
enum Choice { Item(Inner), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Inner { flag: 1, value }) = input;
    value
}
