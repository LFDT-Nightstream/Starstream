token Coin {
  storage { let mut count: u64; }
  mint fn issue() {}
  impl Token {
    fn attach(to: Utxo) { attach(to); }
    fn detach(source: Utxo) {}
  }
}
