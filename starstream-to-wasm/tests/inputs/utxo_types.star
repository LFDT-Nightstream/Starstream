utxo MyUtxo {
}

script fn script_accepts_utxos(utxo: Utxo, my_utxo: MyUtxo) { }

utxo Holder {
    main fn new() {
        yield();
    }
}

utxo Sink {
    main fn new() {
        yield();
    }

    pub fn put(n: i64) { }
}

fn keep(u: Utxo) { }

script fn cast() {
    let u: Utxo = Holder::new();
    let found = Holder::downcast(u);
    match found {
        Option::Some(h) => {
            keep(h);
            keep(h);
        },
        Option::None => {
            error
        },
    }
    match Sink::downcast(u) {
        Option::Some(s) => {
            error
        },
        Option::None => { },
    }
    keep(u);
}

test "Casting a UTXO borrows it" {
    cast();
}

script fn pass_twice() {
    let u: Utxo = Holder::new();
    keep(u);
    keep(u);
}

test "Passing a UTXO to a function twice traps" {
    pass_twice();
}

struct Held {
    u: Utxo,
    n: i64,
}

fn keep_held(held: Held) { }

script fn hold(u: Utxo) -> Held {
    Held {
        u: u,
        n: 1,
    }
}

test "Reading a handle field of a moved struct traps" {
    let held = hold(Holder::new());
    keep_held(held);
    keep(held.u);
}

test "Returning a struct holding a handle moves the handle" {
    let held = hold(Holder::new());
    keep(held.u);
}

script fn replace_receiver() {
    let mut s = Sink::new();
    s.put({
        keep(s);
        s = Sink::new();
        1
    });
}

test "Replacing a method receiver in an argument traps" {
    replace_receiver();
}

abi Counter {
    fn count(n: i64);
}

utxo Spiller {
    main fn new(n: i64) {
        {
            let s = Sink::new();
            s.put(n);
            let u: Utxo = s;
            Sink::downcast(u);
            if u is Counter {
                u.count(n);
            }
        }
        yield();
    }
}

test "Handles kept for calls are not stored at a yield" {
    Spiller::new(1);
}
