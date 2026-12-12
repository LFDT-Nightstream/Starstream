enum Only {
    Pick(i64),
}

fn choose(flag: bool, item: Only) -> i64 {
    let (true, selected) = (flag, 42) else {
        let mut Only::Pick(value) = item;
        value = value + 1;
        return value;
    };
    selected
}
