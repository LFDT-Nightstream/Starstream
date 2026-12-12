token Coin {
  mint fn issue() {}
  fn helper(value: Utxo) {}
  impl Token {
    fn attach(to: Utxo) { helper(to); }
    fn detach(source: Utxo) {}
  }
}
