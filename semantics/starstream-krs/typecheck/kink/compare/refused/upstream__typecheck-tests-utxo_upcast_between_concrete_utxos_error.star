utxo Holder {
    main fn new() {
        yield();
    }
}

utxo Other {
    main fn new() {
        yield();
    }
}

script fn takes(h: Holder) {}

script fn wrong() {
    takes(Other::new());
}
