struct Inner { value: i64 }
enum Choice { Item(Inner) }

fn produce() -> Choice { Choice::Item(Inner { value: 17 }) }

fn choose() -> i64 {
    let Choice::Item(Inner { value }) = produce();
    value
}
