abi MyTokenEvents {
    event Attached(count: u64);
    event Detached(count: u64);
}

token MyToken {
    storage {
        let mut attached: u64;
    }

    mint fn my_mint() {
        attached = 0;
    }

    impl Token {
        fn attach(to: Utxo) {
            attached = attached + 1;
            emit Attached(attached);
        }
        fn detach(source: Utxo) {
            attached = attached - 1;
            emit Detached(attached);
        }
    }
}

utxo Holder {
    main fn new() {
        yield();
    }
}

script fn attach_any(t: Token, to: Utxo) {
    t.attach(to);
}

script fn move_token(holder: Utxo, dest: Utxo) -> Utxo {
    let t = MyToken::my_mint();
    t.attach(holder);
    t.detach(holder);
    t.attach(holder);
    let other = MyToken::my_mint();
    other.attach(holder);
    attach_any(MyToken::my_mint(), dest);
    holder
}

test "Reuse a holder across attach and detach" {
    move_token(Holder::new(), Holder::new());
}

script fn downcast_token(holder: Utxo) {
    let t: Token = MyToken::my_mint();
    let back = match MyToken::downcast(t) {
        Result::Ok(token) => {
            token
        },
        Result::Err(other) => {
            error
        },
    };
    back.attach(holder);
}

test "Downcasting a token to its type moves it into `Ok`" {
    downcast_token(Holder::new());
}

script fn typed_holder() -> Holder {
    let holder = Holder::new();
    let t = MyToken::my_mint();
    t.attach(holder);
    t.detach(holder);
    t.attach(holder);
    let other = MyToken::my_mint();
    other.attach(Holder::new());
    holder
}

test "Attach to and detach from a typed holder" {
    typed_holder();
}
