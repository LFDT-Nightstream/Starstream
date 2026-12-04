struct Inner { flag: bool, value: i64 }
enum Choice { Item(Inner), Empty }

fn choose(input: i64) -> i64 {
    let Choice::Item(Inner { value }) = input else { return -19; };
    value
}
