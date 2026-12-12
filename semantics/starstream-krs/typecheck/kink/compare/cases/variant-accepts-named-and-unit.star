enum Payment {
    Invoice { amount: i64, fee: i64 },
    Waived
}

script fn total(enabled: bool) -> i64 {
    let payment = if (enabled) {
        Payment::Invoice {
            fee: 2,
            amount: 40,
        }
    } else {
        Payment::Waived
    };
    match payment {
        Payment::Invoice { amount, fee } => { amount + fee },
        Payment::Waived => { 0 }
    }
}
