struct Inner { value: i64 }
enum Choice { Item(Inner), Empty }

fn produce(input: Choice) -> Choice { input }

fn choose(input: Choice) -> i64 {
    let Choice::Item(Inner { value }) = produce(input);
    value
}
