struct Amount {
    quantity: i64,
    cleared: bool,
}

enum Payment {
    Waived,
    Credit { amount: Amount, fee: u32 }
}

script fn total() -> i64 {
    42
}
