struct Point { x: i64 }
enum Color { Red, Rgb(i64) }
abi Events {
    event Ping(x: i64);
    effect Ask() -> i64;
    fn tick();
}
utxo Counter {
    main fn new() { yield(Events); }
    impl Events { fn tick() {} }
}
token Coin {
    storage { let mut amount: i64; }
    mint fn create() { amount = 1; }
    impl Token {
        fn attach(u: Utxo) {}
        fn detach(u: Utxo) {}
    }
}
fn answer() -> i64 { 42 }
