utxo Holder {
    main fn new() {
        yield();
    }
}

script fn takes(u: Utxo) { }

script fn upcast_twice() {
    let h = Holder::new();
    takes(h);
    takes(h);
}

test "Upcasting a UTXO twice borrows it" {
    upcast_twice();
}

fn keep(u: Utxo) { }

script fn pass_twice() {
    let h: Utxo = Holder::new();
    keep(h);
    keep(h);
}

test "Passing a UTXO to a function twice traps" {
    pass_twice();
}

struct Held {
    u: Utxo,
}

fn keep_held(held: Held) { }

script fn pass_held_twice() {
    let h: Utxo = Holder::new();
    let held = Held {
        u: h,
    };
    keep_held(held);
    keep(held.u);
}

test "Reading a handle field of a moved struct traps" {
    pass_held_twice();
}

utxo Other {
    main fn new() {
        yield();
    }
}

script fn downcast_back() {
    let u: Utxo = Holder::new();
    let h = match Holder::downcast(u) {
        Option::Some(h) => {
            h
        },
        Option::None => {
            error
        },
    };
    takes(h);
    takes(u);
}

test "Downcasting a UTXO to its type borrows it into `Some`" {
    downcast_back();
}

script fn downcast_other() {
    let u: Utxo = Other::new();
    let back = match Holder::downcast(u) {
        Option::Some(h) => {
            error
        },
        Option::None => {
            u
        },
    };
    takes(back);
}

test "Downcasting a UTXO to another type gives `None`" {
    downcast_other();
}
