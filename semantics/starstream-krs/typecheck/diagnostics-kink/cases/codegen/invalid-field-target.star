utxo Holder {
    main fn create() { yield(); }
    pub fn value() -> i64 { 1 }
}

script fn run() {
    let h = Holder::create();
    let f = h.value;
}
