utxo Holder {
    main fn new() { yield(); }
    pub fn get() -> i64 { 42 }
}

script fn call() {
    let h: Utxo = Holder::new();
    h.get();
}
