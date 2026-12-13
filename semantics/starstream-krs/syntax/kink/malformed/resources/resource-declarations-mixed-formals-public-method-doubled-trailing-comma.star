utxo Parcel {
    main fn start(prefix: i64, pub payload: (i64, bool), tail: bool,) { yield(); }
    pub fn value(prefix: i64, pub payload: (i64, bool), tail: bool,,) -> (i64, bool) { payload }
}
