struct Entry { value: i64 }

fn choose() -> i64 {
    let item = Entry { value: 42 };
    let another = item;
    another.value
}
