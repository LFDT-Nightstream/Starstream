abi MyAbi {
    fn transfer(amount: i64) -> bool;
}

fn test(x: Utxo) {
    if x is MyAbi {
        x.nonexistent();
    }
}
