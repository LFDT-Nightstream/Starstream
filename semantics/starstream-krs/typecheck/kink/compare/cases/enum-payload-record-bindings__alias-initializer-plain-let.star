struct Inner { flag: bool, value: i64 }
enum Choice { Item(Inner) }

fn choose(input: Choice) -> i64 {
    let copy: Choice = input;
    let Choice::Item(Inner { flag, value }) = copy;
    value
}
