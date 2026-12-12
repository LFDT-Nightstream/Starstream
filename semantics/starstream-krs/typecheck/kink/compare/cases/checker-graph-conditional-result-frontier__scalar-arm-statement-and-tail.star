fn choose(flag: bool, take_branch: bool) -> i64 {
    let selected: i64 = if (flag) {
        if (take_branch) { () }
        7
    } else { 0 };
    selected
}
