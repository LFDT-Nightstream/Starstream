contract;

script fn public_value(pub amount: i64) -> i64 {
    amount
}

script fn public_unit(pub amount: i64) {
    let _ = amount;
}
