struct Holder { empty: bool, value: i64 }

fn choose(input: Holder) -> i64 {
    let Holder { empty: (), value } = input;
    value
}
