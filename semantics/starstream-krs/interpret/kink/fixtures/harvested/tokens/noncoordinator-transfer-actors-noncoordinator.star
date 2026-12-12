contract;

token Coin {
    mint fn issue() {
    }

    impl Token {
        fn attach(to: Utxo) {
        }

        fn detach(source: Utxo) {
        }
    }
}

token OuterCoin {
    mint fn issue() {
    }

    impl Token {
        fn attach(to: Utxo) {
            let coin = Coin::issue();
            coin.attach(to);
        }

        fn detach(source: Utxo) {
        }
    }
}

utxo Holder {
    main fn new() {
        yield();
    }

    pub fn route(payment: Token, to: Utxo) {
        payment.attach(to);
    }
}

script fn from_utxo_method() {
    let actor = Holder::new();
    let to = Holder::new();
    let payment = Coin::issue();
    actor.route(payment, to);
}

script fn from_token_callback() {
    let to = Holder::new();
    let payment = OuterCoin::issue();
    payment.attach(to);
}
