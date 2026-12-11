abi Wallet {
    fn deposit();
}

fn keep(u: Utxo) {}

token MyToken {
    mint fn mint() {}

    impl Token {
        fn attach(to: Utxo) {
            if to is Wallet {
                to.deposit();
            }
            keep(to);
        }
        fn detach(source: Utxo) {}
    }
}
