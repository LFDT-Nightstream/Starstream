fn choose(flag: bool, pair: (i64, bool)) -> i64 {
    let (true, selected) = (flag, 42) else {
        let (value, _) = pair else {
            return 9;
        };
        return value;
    };
    selected
}
