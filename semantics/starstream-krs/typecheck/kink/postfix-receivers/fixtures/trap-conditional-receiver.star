contract;

utxo Counter {
    main fn new() { yield(); }
    pub fn value(argument: i64) -> i64 { argument }
}

struct Point { value: i64 }

script fn run() -> i64 {
    ((if (true) { error } else { error }).value)(missing)
}
