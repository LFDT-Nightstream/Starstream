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
