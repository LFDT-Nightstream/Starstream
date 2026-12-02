fn disabled() -> bool {
    false
}

fn flip(flag: bool) -> bool {
    !flag
}

fn choose_flag(flag: bool) -> i64 {
    if (flag) { 1 } else { 0 }
}
