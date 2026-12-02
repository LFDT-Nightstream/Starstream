script fn confirm_payment(owner: Utxo, loaded: Token) {
    runtime assert_transaction_signed_by(PublicKey { dummy: 17 });
}
