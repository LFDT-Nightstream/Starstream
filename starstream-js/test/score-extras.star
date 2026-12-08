script fn update(prog: ScoreProgress) {
    prog.plus_chips(5);
}

struct Item {
    amount: i64,
    price: i64,
}

script fn total_value(item: Item) -> i64 {
    item.amount * item.price
}

script fn new_progress() -> ScoreProgress {
    ScoreProgress::new()
}

script fn spin() {
    while (true) { }
}

script fn attach(t: Token, prog: ScoreProgress) {
    let holder: Utxo = prog;
    t.attach(holder);
}

token Chip {
    storage {
        let mut count: u64;
    }

    mint fn mint() {
        count = 0;
    }

    impl Token {
        fn attach(to: Utxo) { }
        fn detach(source: Utxo) { }
    }
}

script fn attach_chip(c: Chip, prog: ScoreProgress) {
    let holder: Utxo = prog;
    c.attach(holder);
}

test "nothing" { }
