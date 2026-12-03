script fn move_token(t: Token, source: Utxo, dest: Utxo) {
    t.detach(source);
    t.attach(dest);
}
