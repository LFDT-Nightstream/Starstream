token Coin {
  mint fn issue() {}
  impl Token {
    fn attach(attach: Utxo) { attach(attach); }
    fn detach(source: Utxo) {}
  }
}
