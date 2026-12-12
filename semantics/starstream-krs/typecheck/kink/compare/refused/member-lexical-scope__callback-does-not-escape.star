token Coin {
  mint fn issue() {}
  impl Token {
    fn attach(to: Utxo) {}
    fn detach(source: Utxo) {}
  }
}
fn outside(value: Utxo) { attach(value); }
