token Coin {
  mint fn issue() {}
  impl Token {
    fn attach(to: Utxo) { detach(to); }
    fn detach(source: Utxo) {}
  }
}
