
script fn branches(x: i64) -> i64 {
    if (x == 0) {
        return 10;
    } else {
        return 20;
    }
}

script fn chain(x: i64) -> i64 {
    if (x == 0) {
        return 10;
    } else if (x == 1) {
        return 20;
    } else {
        return 30;
    }
}

script fn arms(x: i64) -> i64 {
    match x {
        0 => {
            return 10;
        },
        _ => {
            return 20;
        },
    }
}

script fn block(x: i64) -> i64 {
    {
        return x + 1;
    }
}
