struct Empty {}

struct Amount {
    quantity: i64,
    cleared: bool,
}

enum Payment {
    Waived,
    Debit(Amount, (u8, bool)),
    Credit { amount: Amount, fee: u32 },
    EmptyTuple(),
    EmptyRecord {}
}

enum Impossible {}

script fn total() -> i64 {
    42
}
