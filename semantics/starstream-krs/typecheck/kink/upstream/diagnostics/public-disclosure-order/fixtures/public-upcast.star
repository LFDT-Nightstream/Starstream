utxo Thing {
    main fn new() {
        yield();
    }
}

fn main(pub initial: Utxo, pub replacement: Thing) -> Utxo {
    let pub mut value = initial;
    value = replacement;
    value
}
