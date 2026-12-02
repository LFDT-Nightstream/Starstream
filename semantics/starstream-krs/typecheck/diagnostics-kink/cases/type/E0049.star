abi MyAbi {
    fn transfer(amount: i64) -> bool;
    fn balance() -> i64;
}

fn test(x: Utxo) {
    if x is MyAbi {
        x.transfer(100);
        x.balance();
    }
}
