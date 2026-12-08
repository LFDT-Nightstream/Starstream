abi Observations {
    event AttachedCount(count: u64);
}

token CounterToken {
    storage {
        let mut count: u64;
    }

    mint fn mint() {
        count = 0;
    }

    impl Token {
        fn attach(to: Utxo) {
            count = count + 1;
            emit AttachedCount(count);
        }

        fn detach(source: Utxo) {
            count = count - 1;
        }
    }
}

utxo Holder {
    main fn new() {
        yield();
    }
}

test "Two independent tokens" {
    let source: Utxo = Holder::new();
    let destination: Utxo = Holder::new();
    let first = CounterToken::mint();
    let second = CounterToken::mint();
    first.attach(source);
    second.attach(destination);
    first.detach(source);
    first.attach(destination);
}
