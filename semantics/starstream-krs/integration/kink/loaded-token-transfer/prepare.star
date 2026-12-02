script fn prepare_transfer(t: Token) {
    send_single_token(PublicKey { dummy: 17 }, t);
    let destination = PayToPublicKey::start(PublicKey { dummy: 18 });
}
