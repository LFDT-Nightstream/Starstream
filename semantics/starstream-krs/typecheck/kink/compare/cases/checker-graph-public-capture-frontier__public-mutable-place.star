abi Hooks {
    effect Add();
    effect Triple();
}

script fn run() -> i64 {
    let pub mut count: i64 = 2;
    try {
        raise Add();
        raise Triple();
    } with Add() {
        count = count + 7;
    } with Triple() {
        count = count * 3;
    }
    count
}
