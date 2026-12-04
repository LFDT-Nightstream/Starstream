struct Inner { opt: Option<i64>, flag: bool }
enum Choice { Item { item: Inner } }

fn choose(input: Choice) -> i64 {
    let Choice::Item { item: Inner { opt: Option::Some(value), flag: _ } } = input;
    value
}
