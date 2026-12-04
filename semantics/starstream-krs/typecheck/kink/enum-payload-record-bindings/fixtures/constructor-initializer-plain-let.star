struct Inner { flag: bool, value: i64 }
enum Choice { Item(Inner) }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Inner { flag, value }) = Choice::Item(Inner { flag: true, value: 48 });
    value
}
