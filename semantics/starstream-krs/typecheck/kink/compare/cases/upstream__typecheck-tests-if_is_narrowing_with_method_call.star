abi TokenAbi {
    fn transfer(amount: i64) -> bool;
}

fn test(x: Utxo) {
    if x is TokenAbi {
        x.transfer(100);
    }
}
