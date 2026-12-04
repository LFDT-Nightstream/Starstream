contract;

import Counter from "./functions.star";

token Counter {
    mint fn open() {}
    mint fn open() {}
    impl Token { fn attach(to: Utxo) {} fn detach(source: Utxo) {} }
}

script fn run() -> i64 { Counter::ping() }
