token Payment {
    storage {
        let mut total: u64;
    }

    mint fn issue() {
        total = 7;
    }

    burn fn close() -> u64 {
        total
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}

token Voucher {
    storage {
        let mut total: u64;
    }

    mint fn issue() {
        total = 7;
    }

    burn fn close() -> u64 {
        total
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}
