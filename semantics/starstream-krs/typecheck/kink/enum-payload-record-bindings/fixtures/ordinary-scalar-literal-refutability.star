struct Inner { flag: bool, value: i64 }

fn choose(input: Inner) -> i64 {
    let Inner { flag: true, value } = input;
    value
}
