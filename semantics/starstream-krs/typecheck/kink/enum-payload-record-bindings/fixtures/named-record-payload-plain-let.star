struct Inner { flag: bool, value: i64 }
enum Choice { Named { item: Inner } }

fn choose(input: Choice) -> i64 {
    let Choice::Named { item: Inner { value, flag } } = input;
    if (flag) { value } else { -19 }
}
