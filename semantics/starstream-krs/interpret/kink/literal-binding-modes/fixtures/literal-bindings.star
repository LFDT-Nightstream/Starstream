script fn select(flag: i64) -> i64 {
    let mut count = 0;
    let mut (): () = {
        count = count + 1;
        ()
    };
    let mut () = {
        count = count + 2;
        ()
    } else {
        return -90;
    };
    let mut 1: i64 = flag else {
        return count - 20;
    };
    count + 40
}
