token Badge {
    storage {
        let mut count: u64;
    }

    mint fn issue() {
        count = 1;
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}

utxo Holder {
    main fn new() {
        yield();
    }
}

test "Move a badge to the third holder" {
    let source: Utxo = Holder::new();
    let unused = Holder::new();
    let destination: Utxo = Holder::new();
    let badge: Badge = Badge::issue();
    badge.attach(source);
    badge.detach(source);
    badge.attach(destination);
}
