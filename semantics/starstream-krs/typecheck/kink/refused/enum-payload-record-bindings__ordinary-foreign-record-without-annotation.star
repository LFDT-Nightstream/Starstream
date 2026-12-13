struct Inner { value: i64 }
struct Other { value: i64 }

fn choose(input: Inner) -> i64 {
    let Other { value } = input;
    value
}
