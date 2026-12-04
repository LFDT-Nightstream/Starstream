struct Inner { flag: bool, value: i64 }
enum Choice { Item(Inner), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Missing::Other { flag, value }) = input else { return -19; };
    value
}
