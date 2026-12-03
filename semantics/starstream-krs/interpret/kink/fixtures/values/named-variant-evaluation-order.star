enum Payment {
    Invoice { amount: i64, fee: i64 },
    Waived,
}

fn observe_amount() -> i64 {
    emit Seen(1);
    40
}

fn observe_fee() -> i64 {
    emit Seen(2);
    2
}

abi Observations {
    event Seen(field: i64);
}

script fn run() -> i64 {
    let value = Payment::Invoice {
        fee: observe_fee(),
        amount: observe_amount(),
    };
    match value {
        Payment::Invoice { amount, fee } => { amount + fee },
        Payment::Waived => { 0 }
    }
}
