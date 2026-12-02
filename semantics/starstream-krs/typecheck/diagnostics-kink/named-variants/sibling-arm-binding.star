enum Payment {
    Invoice { amount: i64, fee: i64 },
    Waived
}

script fn total() -> i64 {
    let payment = Payment::Invoice { amount: 40, fee: 2 };
    match payment {
        Payment::Invoice { amount, fee } => { amount + fee },
        Payment::Waived => { fee }
    }
}
