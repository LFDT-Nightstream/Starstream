    token PaymentToken {
        storage { let mut amount: u64; }
        mint fn issue(pub value: u64) { amount = value; }
        impl Token {
            fn attach(to: Utxo) {}
            fn detach(source: Utxo) {}
        }
    }
    script fn mint_payment() {
        let payment: Token = PaymentToken::issue(42);
        send_single_token(PublicKey { dummy: 17 }, payment);
    }
