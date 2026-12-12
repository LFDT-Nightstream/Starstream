struct Pair { value: i64 }

utxo Patterns {
    main fn new() { yield(); }

    fn typed(flag: bool) -> i64 {
        let true: bool = flag else { return 0; };
        1
    }

    fn terminal_typed(flag: bool) {
        let true: bool = flag else { return; };
    }

    fn modified(flag: bool) -> i64 {
        let mut true = flag else { return 0; };
        1
    }

    fn terminal_modified(flag: bool) {
        let mut true = flag else { return; };
    }

    fn named(flag: bool) -> bool {
        let value = flag else { return false; };
        value
    }

    fn terminal_named(flag: bool) {
        let value = flag else { return; };
    }

    fn terminal_record(pair: Pair) {
        let Pair { value } = pair else { return; };
    }
}
