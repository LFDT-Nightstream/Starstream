fn f(choose: bool, pair: (i64, bool)) -> i64 {
    let (value, _): (i64, bool) = if (choose) { pair } else { (7, false) } else { return 0; };
    value
}
