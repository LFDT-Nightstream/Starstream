struct Envelope {
    coordinates: (i64, bool),
    decision: Result<i64, bool>,
}

enum Delivery {
    Invoice {
        amount: i64,
        fee: u8,
    },
    Waived,
}
