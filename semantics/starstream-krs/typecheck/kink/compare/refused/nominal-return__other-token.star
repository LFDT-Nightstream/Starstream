token First {
    storage { let mut size: u64; }
    mint fn issue() { size = 1; }
    impl Token { fn attach(to: Utxo) {} fn detach(source: Utxo) {} }
}

token Second {
    storage { let mut size: u64; }
    mint fn issue() { size = 1; }
    impl Token { fn attach(to: Utxo) {} fn detach(source: Utxo) {} }
}

script fn choose() -> First { Second::issue() }
