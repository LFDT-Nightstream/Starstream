struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
struct Outer { item: Inner }

fn choose(input: Outer) -> i64 {
    let Outer { item: Other { value } } = input;
    value
}
