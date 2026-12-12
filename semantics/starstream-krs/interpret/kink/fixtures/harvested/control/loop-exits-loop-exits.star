fn below_limit(value: i64) -> bool {
    value < 2
}

script fn ordinary_return(enter: bool) -> i64 {
    while (enter) {
        return 7;
    }
    11
}

script fn prepared_return(value: i64) -> i64 {
    while ({
        let keep_going = below_limit(value);
        keep_going
    }) {
        return 13;
    }
    17
}

script fn prepared_repeat() -> i64 {
    let mut value = 0;
    while ({
        let keep_going = below_limit(value);
        keep_going
    }) {
        value = value + 1;
    }
    value
}

script fn ordinary_trap(enter: bool) {
    while (enter) {
        error;
    }
}

script fn prepared_trap(value: i64) {
    while ({
        let keep_going = below_limit(value);
        keep_going
    }) {
        error;
    }
}
