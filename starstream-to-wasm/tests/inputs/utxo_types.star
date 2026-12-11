utxo MyUtxo {
}

script fn script_accepts_utxos(utxo: Utxo, my_utxo: MyUtxo) { }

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

struct Numbered {
    u: Utxo,
    n: i64,
}

script fn number(u: Utxo) -> Numbered {
    Numbered {
        u: u,
        n: 1,
    }
}

test "Returning a struct holding a handle moves the handle" {
    let numbered = number(Holder::new());
    numbered.u.detach();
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

fn take_second(n: i64, h: Option<Holder>) {
    match h {
        Option::Some(holder) => {
            takes(holder);
        },
        Option::None => {
            error
        },
    }
}

script fn downcast_operand() {
    let u: Utxo = Holder::new();
    take_second(1, Holder::downcast(u));
    let (n, h) = (1, Holder::downcast(u));
    take_second(n, h);
}

test "Downcasting a UTXO after another operand" {
    downcast_operand();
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

script fn downcast_branch(first: bool) {
    let a: Utxo = Holder::new();
    let b: Utxo = Other::new();
    let h = match Holder::downcast(if (first) {
        a
    } else {
        b
    }) {
        Option::Some(h) => {
            h
        },
        Option::None => {
            error
        },
    };
    takes(h);
    takes(a);
    takes(b);
}

test "Downcasting a branch borrows its handles" {
    downcast_branch(true);
}

utxo Sink {
    main fn new() {
        yield();
    }

    pub fn put(n: i64) { }
}

fn keep_sink(s: Sink) { }

script fn move_receiver() {
    let s = Sink::new();
    s.put({
        keep_sink(s);
        1
    });
}

test "Moving a method receiver in an argument traps" {
    move_receiver();
}

script fn replace_receiver() {
    let mut s = Sink::new();
    s.put({
        keep_sink(s);
        s = Sink::new();
        1
    });
}

test "Replacing a moved method receiver in an argument traps" {
    replace_receiver();
}

abi Counter {
    fn count(n: i64);
}

utxo Spiller {
    main fn new(a: i64, b: i64, c: i64, d: i64) {
        {
            let s = Sink::new();
            s.put(a);
            s.put(b);
            let u: Utxo = s;
            Sink::downcast(u);
            if u is Counter {
                u.count(c);
            }
            if u is Counter {
                u.count(d);
            }
        }
        yield();
    }
}

test "Handles kept for calls are not stored at a yield" {
    Spiller::new(1, 2, 3, 4);
}
