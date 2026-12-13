token Coin {
  mint fn issue() {}
  impl Token {
    fn attach(to: Utxo) { attach(to); }
    fn detach(source: Utxo) {}
  }
}
