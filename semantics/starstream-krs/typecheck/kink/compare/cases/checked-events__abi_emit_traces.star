abi Events {
    event Transfer(sender: i64, to: i64, amount: i64);
    event Log(message: i64);
}

fn transfer(sender: i64, to: i64, amount: i64) {
    emit Transfer(sender, to, amount);
    emit Log(amount);
}
