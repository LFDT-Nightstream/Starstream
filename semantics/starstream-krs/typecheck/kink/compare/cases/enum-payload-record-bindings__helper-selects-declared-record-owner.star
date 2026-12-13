struct Inner { value: i64 }
struct Other { value: i64 }
enum Choice { Item(Inner) }
enum Returned { Item(Other) }

fn produce(input: Choice) -> Returned { input }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Other { value }) = produce(input);
    value
}
