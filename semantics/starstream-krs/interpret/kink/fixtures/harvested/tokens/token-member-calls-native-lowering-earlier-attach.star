token Coin {
  storage { let mut count: u64; }
  mint fn issue() {}
  impl Token {
    fn attach(to: Utxo) {}
    fn detach(source: Utxo) { attach(source); }
  }
}
