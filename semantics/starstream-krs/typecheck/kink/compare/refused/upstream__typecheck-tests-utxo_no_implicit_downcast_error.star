utxo Holder {
    main fn new() {
        yield();
    }
}

script fn narrow(u: Utxo) {
    let h: Holder = u;
}
