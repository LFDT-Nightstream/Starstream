token Coin {
  mint fn issue() {}
  fn helper(value: Utxo) { attach(value); }
  impl Token {
    fn attach(to: Utxo) {}
    fn detach(source: Utxo) {}
  }
}
