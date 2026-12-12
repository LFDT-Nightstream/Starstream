abi TokenAbi {
    event Transfer(sender: i64, to: i64, amount: i64);
    fn transfer(amount: i64) -> bool;
    fn balance() -> i64;
}
