contract;

utxo Holder {
    main fn start() {
        yield();
    }

    pub fn keep() {
        return;
    }
}

script fn attach_to(payment: Token, holder: Utxo) {
    payment.attach(holder);
}
