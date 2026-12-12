abi A {
    fn advance();
    fn peek() -> i64;
}

fn probe(x: Utxo) {
    if x is A {
        let before = x;
        let after = x;
        before.advance();
        after.peek();
    }
}
