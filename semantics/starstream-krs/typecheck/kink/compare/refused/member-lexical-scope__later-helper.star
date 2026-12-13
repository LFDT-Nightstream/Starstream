token Coin {
  mint fn issue() {}
  impl Token {
    fn attach(to: Utxo) { helper(to); }
    fn detach(source: Utxo) {}
  }
  fn helper(value: Utxo) {}
}
