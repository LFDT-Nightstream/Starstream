script fn transfer_loaded(t: MyToken, source: Utxo, destination: Utxo) {
    t.detach(source);
    attach_any(t, destination);
}
