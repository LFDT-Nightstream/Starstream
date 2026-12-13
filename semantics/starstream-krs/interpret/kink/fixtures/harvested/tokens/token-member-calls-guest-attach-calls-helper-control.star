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

    fn other(to: Utxo) {}

    impl Token {
        fn attach(to: Utxo) {
            count = count + 1;
            if (count == 2) {
                other(to);
                count = count + 100;
            } else {
                count = count + 0;
            }
            emit Count(count);
        }

        fn detach(source: Utxo) {}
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
