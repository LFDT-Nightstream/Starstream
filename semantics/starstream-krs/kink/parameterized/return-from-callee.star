fn choose(x: i64) -> i64 {
    if (x == 0) {
        return 40;
    };
    5
}

script fn run(x: i64) -> i64 {
    let bonus = 2;
    choose(x) + bonus
}
