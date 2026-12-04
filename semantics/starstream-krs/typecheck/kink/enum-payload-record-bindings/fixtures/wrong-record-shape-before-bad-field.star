struct Inner { flag: bool, value: i64 }
struct Other { value: bool }
enum Choice { Item(Inner), Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Other { extra: value }) = input else { return -19; };
    value
}
