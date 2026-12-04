import Counter from "./functions.star";

utxo Counter {
    main fn open() { yield(); }
    pub fn value() -> i64 { 40 }
}

fn later() -> i64 { 7 }
