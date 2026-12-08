utxo Holder {
    main fn new() {
        yield();
    }
}

script fn takes(u: Utxo) { }

script fn upcast_twice() {
    let h = Holder::new();
    takes(h);
    takes(h);
}

test "Upcasting a UTXO twice traps" {
    upcast_twice();
}
