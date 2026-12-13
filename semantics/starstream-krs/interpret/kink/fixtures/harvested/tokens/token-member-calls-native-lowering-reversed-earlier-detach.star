token Coin {
  storage { let mut count: u64; }
  mint fn issue() {}
  impl Token {
    fn detach(source: Utxo) {}
    fn attach(to: Utxo) { detach(to); }
  }
}
