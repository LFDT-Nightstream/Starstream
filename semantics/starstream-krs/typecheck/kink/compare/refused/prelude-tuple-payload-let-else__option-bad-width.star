fn choose(subject: Option<(i64, u8)>) -> i64 {
    let Option::Some((value, 0x100)) = subject else { return -1; };
    value
}
