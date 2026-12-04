struct Inner { flag: bool, value: i64 }
struct Outer { item: Inner }

fn choose(input: Outer) -> i64 {
    let Outer { item: Inner { flag, value } } = input;
    value
}
