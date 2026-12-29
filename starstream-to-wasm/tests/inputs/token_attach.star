abi MyTokenEvents {
    event Attached(pub count: u64);
    event Detached(pub count: u64);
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

script fn move_token(source: Utxo, dest: Utxo) {
    MyToken::my_mint().attach(source);
    let Option::Some(t) = MyToken::detach(source) else {
        return;
    };
    attach_any(t, dest);
}

test "Attach a token to concrete utxos" {
    move_token(Holder::new(), Holder::new());
}

script fn attach_twice(holder: Utxo) {
    let t = MyToken::my_mint();
    t.attach(holder);
    t.attach(holder);
}

test "Attaching a moved token traps" {
    attach_twice(Holder::new());
}

script fn attach_downcast(holder: Utxo) {
    let t: Token = MyToken::my_mint();
    let Result::Ok(back) = MyToken::downcast(t) else {
        return;
    };
    back.attach(holder);
}

test "Downcasting a token to its type moves it into `Ok`" {
    attach_downcast(Holder::new());
}

token Marker {
    storage {
        let mut marked: bool;
    }

    mint fn mark() {
        marked = true;
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}

script fn detach_below() {
    let holder = Holder::new();
    MyToken::my_mint().attach(holder);
    Marker::mark().attach(holder);
    let Option::Some(t) = MyToken::detach(holder) else {
        return;
    };
    let Option::None = MyToken::detach(holder) else {
        return;
    };
    let Option::Some(marker) = Marker::detach(holder) else {
        return;
    };
    t.attach(holder);
}

test "Detach the last token of a type from under one of another type" {
    detach_below();
}

script fn attach_through_branches(a: Utxo, b: Utxo) {
    MyToken::my_mint().attach(if (true) {
        a
    } else {
        b
    });
    MyToken::my_mint().attach(a);
}

test "A branching holder borrows its handles" {
    attach_through_branches(Holder::new(), Holder::new());
}
