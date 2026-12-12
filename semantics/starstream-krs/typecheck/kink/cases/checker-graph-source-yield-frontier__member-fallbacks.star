enum Choice { Pick(i64), Missing }

utxo Fallbacks {
    main fn new() { yield(); }

    fn literal(flag: bool) -> i64 {
        let true = flag else { return 0; };
        1
    }

    fn terminal_literal(flag: bool) {
        let true = flag else { return; };
    }

    fn modified(choice: Choice) -> i64 {
        let mut Choice::Pick(value) = choice else { return 0; };
        value = value + 1;
        value
    }

    fn terminal_modified(choice: Choice) {
        let mut Choice::Pick(value) = choice else { return; };
    }

    fn annotated(choice: Choice) -> i64 {
        let Choice::Pick(value): Choice = choice else { return 0; };
        value
    }

    fn terminal_annotated(choice: Choice) {
        let Choice::Pick(value): Choice = choice else { return; };
    }
}
