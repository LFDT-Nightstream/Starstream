abi MyTokenEvents {
    event Test(pub total: u64);
}

token MyToken {
    storage {
        let mut total: u64;
    }

    mint fn my_mint() {
        total = 1;
    }

    burn fn my_burn() -> u64 {
        emit Test(total);
        total
    }

    pub fn my_total() -> u64 {
        total
    }

    pub fn my_add(pub amount: u64) {
        total = total + amount;
    }

    pub fn my_split(pub amount: u64) -> Token {
        total = total - amount;
        MyToken::my_mint()
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}

script fn call_token_mint() {
    let t: MyToken = MyToken::my_mint();
    emit Test(10);
    t.my_add(5);
    emit Test(t.my_total());
    match MyToken::downcast(t.my_split(2)) {
        Result::Ok(part) => {
            emit Test(part.my_burn());
        },
        Result::Err(other) => {
            error
        },
    }
    let ret = t.my_burn();
    emit Test(20);
    emit Test(ret);
}
