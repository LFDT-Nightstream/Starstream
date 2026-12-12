utxo Holder {
    main fn new() { yield(); }
    pub fn get() -> i64 { 42 }
}

script fn call() -> i64 {
    let h = Holder::new();
    h.get()
}
