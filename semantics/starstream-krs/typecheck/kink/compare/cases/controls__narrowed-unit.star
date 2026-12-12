abi Observation {
    fn value();
}

script fn call(h: Utxo) {
    if h is Observation {
        h.value();
    }
}
