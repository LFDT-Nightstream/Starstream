fn compute(flag: bool) -> i64 {
    if (flag) {
        return 1;
    }
}

fn chain(x: i64) -> i64 {
    if (x == 0) {
        return 1;
    } else if (x == 1) {
        return 2;
    }
}

fn unit(flag: bool) {
    if (flag) {
        return;
    }
}
