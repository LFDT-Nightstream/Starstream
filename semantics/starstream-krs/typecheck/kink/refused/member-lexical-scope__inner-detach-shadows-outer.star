fn detach() {}
token Coin {
  mint fn issue() {}
  impl Token {
    fn detach(source: Utxo) {}
    fn attach(to: Utxo) { detach(); }
  }
}
