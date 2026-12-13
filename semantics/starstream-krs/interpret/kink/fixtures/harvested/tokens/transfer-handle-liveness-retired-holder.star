abi TokenEvents {
    event Burned(total: u64);
}

token Payment {
    storage {
        let mut total: u64;
    }

    mint fn new() {
        total = 7;
    }

    burn fn burn() -> u64 {
        emit Burned(total);
        total
    }

    burn fn fail() {
        error;
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}

utxo Holder {
    main fn new(active: bool) {
        if (!active) {
            return;
        }
        yield();
    }
}

script fn run() {
    let token = Payment::new();
    let holder = Holder::new(false);
    token.attach(holder);
}
