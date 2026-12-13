utxo Holder {
    main fn new() {
        yield();
    }
}

script fn takes(u: Utxo) {}

script fn early(flag: bool) -> Utxo {
    if (flag) {
        return Holder::new();
    }
    Holder::new()
}

script fn upcasts() -> Utxo {
    takes(Holder::new());
    let a: Utxo = Holder::new();
    takes(a);
    let mut b: Utxo = Holder::new();
    b = Holder::new();
    b
}

test "erasure-control" { upcasts(); }
