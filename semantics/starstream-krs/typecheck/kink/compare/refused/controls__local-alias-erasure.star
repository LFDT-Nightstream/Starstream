utxo Holder {
    main fn new() { yield(); }
    pub fn get() -> i64 { 42 }
}

script fn call(h: Utxo) {
    let alias = h;
    alias.get();
}
