abi TokenEvents {
    event Burned(amount: u64);
    event Returned(amount: u64);
    event MintProgress(amount: u64);
    event Continued(amount: u64);
}

token Payment {
    storage {
        let mut total: u64;
    }

    mint fn new() {
        total = 7;
    }

    mint fn fail() {
        total = 19;
        emit MintProgress(total);
        error;
    }

    burn fn update_and_burn() -> u64 {
        total = 11;
        emit Burned(total);
        total
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}

script fn burn_writes() {
    let token = Payment::new();
    let value = token.update_and_burn();
    emit Returned(value);
}

script fn mint_fails() {
    let _token = Payment::fail();
    emit Continued(99);
}
