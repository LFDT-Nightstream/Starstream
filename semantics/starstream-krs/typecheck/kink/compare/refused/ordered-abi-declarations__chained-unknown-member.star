abi B { fn finish(value: i8) -> i64; }
abi A { fn next() -> B; }
fn transfer(x: Utxo, flag: bool) {
    if x is A {
        let alias = if (flag) { x } else { x };
        let next = alias.next();
        next.missing(7);
    }
}
