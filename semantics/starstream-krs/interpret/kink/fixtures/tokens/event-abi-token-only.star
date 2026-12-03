abi Badges {
    event Issued(count: u64);
}

token Badge {
    storage {
        let mut count: u64;
    }

    mint fn issue() {
        count = 1;
        emit Issued(count);
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}
