struct Inner { flag: bool, value: i64 }
enum Choice { Item(Inner), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Inner { flag: 1, flag: _, value }) = input else { return -19; };
    value
}
