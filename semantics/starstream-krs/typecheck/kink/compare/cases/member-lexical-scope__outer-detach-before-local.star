fn detach() {}
token Coin {
  mint fn issue() {}
  impl Token {
    fn attach(to: Utxo) { detach(); }
    fn detach(source: Utxo) {}
  }
}
