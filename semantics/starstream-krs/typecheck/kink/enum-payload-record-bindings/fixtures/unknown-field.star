struct Inner { flag: bool, value: i64 }
enum Choice { Named { item: Inner }, Empty }

fn choose(input: Choice) -> i64 {
    let Choice::Named { item: Inner { flag, extra: value } } = input else { return -19; };
    value
}
