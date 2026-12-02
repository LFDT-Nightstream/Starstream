abi Events {
    event Transfer(sender: i64, to: i64);
}

fn main() {
    emit Transfer(1, true);
}
