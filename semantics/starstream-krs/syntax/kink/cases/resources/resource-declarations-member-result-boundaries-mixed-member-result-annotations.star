
utxo Parcel {
    main fn start(pub ready: bool, seed: i64,) -> () { yield(); }
    fn helper(value: Option<Result<i64, bool>>,) -> Option<Result<i64, bool>> { value }
    pub fn read(pub seed: i64, ready: bool,) -> (Option<i64>, bool) { (Some(seed), ready) }
    storage {}
    impl Status {
        fn read(pub value: (Option<i64>, bool),) -> (Option<i64>, bool) { value }
    }
}
