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
    attach_any(MyToken::my_mint(), dest);
}

test "Attach a token to concrete utxos" {
    move_token(Holder::new(), Holder::new());
}

script fn reuse_holder(holder: Utxo, dest: Utxo) -> Utxo {
    MyToken::my_mint().attach(holder);
    let Option::Some(t) = MyToken::detach(holder) else {
        return holder;
    };
    t.attach(holder);
    MyToken::my_mint().attach(holder);
    attach_any(MyToken::my_mint(), dest);
    holder
}

test "Reuse a holder across attach and detach" {
    reuse_holder(Holder::new(), Holder::new());
}

script fn attach_typed() {
    let h = Holder::new();
    MyToken::my_mint().attach(h);
    let Option::Some(t) = MyToken::detach(h) else {
        return;
    };
    t.attach(h);
}

test "Attach to and detach from a typed holder" {
    attach_typed();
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

fn unwrap(result: Result<MyToken, Token>) -> MyToken {
    match result {
        Result::Ok(token) => {
            token
        },
        Result::Err(other) => {
            error
        },
    }
}

script fn attach_downcast(holder: Utxo) {
    let t: Token = MyToken::my_mint();
    unwrap(MyToken::downcast(t)).attach(holder);
}

test "Downcasting a token to attach it" {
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

script fn detach_below(holder: Utxo) {
    MyToken::my_mint().attach(holder);
    Marker::mark().attach(holder);
    match MyToken::detach(holder) {
        Option::Some(t) => {
            t.attach(holder);
        },
        Option::None => {
            error
        },
    }
    match Marker::detach(holder) {
        Option::Some(marker) => {
            marker.attach(holder);
        },
        Option::None => {
            error
        },
    }
}

test "Detach the last token of a type from under one of another type" {
    detach_below(Holder::new());
}

script fn detach_missing(holder: Utxo) {
    Marker::mark().attach(holder);
    match MyToken::detach(holder) {
        Option::Some(t) => {
            error
        },
        Option::None => { },
    }
}

test "Detaching from a UTXO without a token of the type gives `None`" {
    detach_missing(Holder::new());
}

script fn attach_twice(holder: Utxo) {
    let t = MyToken::my_mint();
    t.attach(holder);
    t.attach(holder);
}

test "Attaching a moved token traps" {
    attach_twice(Holder::new());
}

script fn attach_through_branches(a: Utxo, b: Utxo, first: bool) {
    MyToken::my_mint().attach(if (first) {
        a
    } else {
        b
    });
    MyToken::my_mint().attach(a);
    MyToken::my_mint().attach(b);
}

test "A branching holder borrows its handles" {
    attach_through_branches(Holder::new(), Holder::new(), true);
}
