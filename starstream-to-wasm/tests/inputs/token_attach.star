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
    to.attach(t);
}

script fn move_token(source: Utxo, dest: Utxo) {
    source.attach(MyToken::my_mint());
    attach_any(MyToken::my_mint(), dest);
}

test "Attach a token to concrete utxos" {
    move_token(Holder::new(), Holder::new());
}

script fn reuse_holder(holder: Utxo, dest: Utxo) -> Utxo {
    holder.attach(MyToken::my_mint());
    let Option::Some(t) = holder.detach() else {
        return holder;
    };
    holder.attach(t);
    holder.attach(MyToken::my_mint());
    attach_any(MyToken::my_mint(), dest);
    holder
}

test "Reuse a holder across attach and detach" {
    reuse_holder(Holder::new(), Holder::new());
}

script fn attach_typed() {
    let h = Holder::new();
    h.attach(MyToken::my_mint());
    let Option::Some(t) = h.detach() else {
        return;
    };
    h.attach(t);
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
    holder.attach(back);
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
    holder.attach(unwrap(MyToken::downcast(t)));
}

test "Downcasting a token in an argument of `attach`" {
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

script fn detach_last(holder: Utxo) {
    holder.attach(MyToken::my_mint());
    holder.attach(Marker::mark());
    let Option::Some(last) = holder.detach() else {
        return;
    };
    holder.attach(last);
}

test "Detach the most recently attached token" {
    detach_last(Holder::new());
}

script fn detach_empty(holder: Utxo) {
    let Option::None = holder.detach() else {
        return;
    };
    holder.attach(MyToken::my_mint());
    let Option::Some(t) = holder.detach() else {
        return;
    };
    let Option::None = holder.detach() else {
        return;
    };
    holder.attach(t);
}

test "Detaching from a UTXO without tokens gives `None`" {
    detach_empty(Holder::new());
}

script fn attach_twice(holder: Utxo) {
    let t = MyToken::my_mint();
    holder.attach(t);
    holder.attach(t);
}

test "Attaching a moved token traps" {
    attach_twice(Holder::new());
}

script fn attach_through_branches(a: Utxo, b: Utxo, first: bool) {
    (if (first) {
        a
    } else {
        b
    }).attach(MyToken::my_mint());
    a.attach(MyToken::my_mint());
    b.attach(MyToken::my_mint());
}

test "A branching receiver borrows its handles" {
    attach_through_branches(Holder::new(), Holder::new(), true);
}

utxo Keeper {
    main fn new() {
        yield();
    }

    pub fn keep(h: Holder) { }
}

script fn attach_to_replaced() {
    let keeper = Keeper::new();
    let mut h = Holder::new();
    h.attach({
        keeper.keep(h);
        h = Holder::new();
        MyToken::my_mint()
    });
    match h.detach() {
        Option::Some(t) => {
            h.attach(t);
        },
        Option::None => {
            error
        },
    }
}

test "Attaching to a replaced holder uses its new handle" {
    attach_to_replaced();
}
