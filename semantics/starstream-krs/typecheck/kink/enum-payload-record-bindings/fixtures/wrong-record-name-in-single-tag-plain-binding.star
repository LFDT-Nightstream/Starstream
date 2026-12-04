struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
enum Choice { Item(Inner) }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Other { flag, value }) = input;
    value
}
