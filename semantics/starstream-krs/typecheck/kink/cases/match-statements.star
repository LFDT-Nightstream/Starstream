script fn update_and_continue(flag: bool) -> i64 {
    let mut count: i64 = 0;
    match {
        count = count + 1;
        flag
    } {
        true => {
            let step: i64 = 10;
            count = count + step;
            count
        },
        false => {
            count = count + 20;
            count
        },
    }
    count + 1
}

script fn return_from_arm(flag: bool) -> i64 {
    match flag {
        true => {
            return 27;
        },
        false => {},
    }
    4
}
