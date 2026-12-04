import Counter from "./functions.star";

token Counter {
    mint fn open() {}
    impl Token { fn attach(to: Utxo) {} fn detach(source: Utxo) {} }
}

fn later() -> i64 { 7 }
