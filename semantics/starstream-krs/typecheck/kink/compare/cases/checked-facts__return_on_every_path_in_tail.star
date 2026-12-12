fn branches(flag: bool) -> i64 {
    if (flag) {
        return 1;
    } else {
        return 2;
    }
}

fn chain(x: i64) -> i64 {
    if (x == 0) {
        return 1;
    } else if (x == 1) {
        return 2;
    } else {
        return 3;
    }
}

fn arms(x: i64) -> i64 {
    match x {
        0 => {
            return 1;
        },
        _ => {
            return 2;
        },
    }
}

fn block() -> i64 {
    {
        return 1;
    }
}
