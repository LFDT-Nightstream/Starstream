script fn mint_after_input(owner: Utxo, loaded: Token) {
    let payment: Token = PaymentToken::issue(42);
    payment.attach(owner);
}
