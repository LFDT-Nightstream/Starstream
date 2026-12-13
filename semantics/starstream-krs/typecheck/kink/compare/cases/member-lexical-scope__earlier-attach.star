token Coin {
  mint fn issue() {}
  impl Token {
    fn attach(to: Utxo) {}
    fn detach(source: Utxo) { attach(source); }
  }
}
