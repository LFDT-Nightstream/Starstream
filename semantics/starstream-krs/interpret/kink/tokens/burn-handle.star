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

    burn fn send(to: Utxo) { }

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

script fn burn_attached() {
    let token = Payment::new();
    let holder: Utxo = Holder::new();
    token.attach(holder);
    token.burn();
}

script fn burn_twice() {
    let token = Payment::new();
    token.burn();
    token.burn();
}

script fn burn_with_handle() {
    let token = Payment::new();
    token.send(Holder::new());
}

script fn fail_burn() {
    let token = Payment::new();
    token.fail();
}
