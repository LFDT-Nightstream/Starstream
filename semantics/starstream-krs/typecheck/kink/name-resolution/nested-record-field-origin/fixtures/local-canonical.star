struct Inner { flag: bool, value: i64 }
struct Other { flag: bool, value: i64 }
struct Holder { control: bool, item: Inner }
struct Outer { inner: Holder, ordinal: i64 }

fn choose(input: Outer) -> i64 {
    match input.inner.item {
        Inner { value, flag: _ } => { value },
    }
}
