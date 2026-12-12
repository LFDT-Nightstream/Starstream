abi CoinEvents {
    event Burned(amount: u64, remaining: u64);
}

token Coin {
    storage {
        let mut total: u64;
    }

    mint fn new() {
        total = 10;
    }

    burn fn burn(amount: u64) -> u64 {
        let remaining = total - amount;
        emit Burned(amount, remaining);
        remaining
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}

script fn burn_scalar() -> u64 {
    let coin = Coin::new();
    let remaining = coin.burn(3);
    emit Burned(0, remaining);
    remaining
}
