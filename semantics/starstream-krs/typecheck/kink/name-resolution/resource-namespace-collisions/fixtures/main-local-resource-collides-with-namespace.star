contract;

import Counter from "./functions.star";

utxo Counter {
    main fn open() { yield(); }
    pub fn value() -> i64 { 40 }
}

script fn run() -> i64 { Counter::ping() }
