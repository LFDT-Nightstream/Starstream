struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }

fn choose(input: Inner) -> i64 {
    let Other { flag, value } = input;
    missing + value
}
