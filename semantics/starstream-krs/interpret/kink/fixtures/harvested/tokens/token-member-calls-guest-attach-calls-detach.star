abi Observations {
    event Count(value: u64);
}

token Coin {
    storage {
        let mut count: u64;
    }

    mint fn issue() {
        count = 1;
    }

    impl Token {
        fn detach(source: Utxo) {
            count = count + 10;
            emit Count(count);
        }

        fn attach(to: Utxo) {
            count = count + 20;
            detach(to);
            emit Count(count + 100);
        }
    }
}

utxo Holder {
    main fn new() {
        yield();
    }
}

test "Observe" {
    let payment = Coin::issue();
    payment.attach(Holder::new());
}
