abi Marker {
    event Seen();
}

utxo Marked {
    main fn new() {
        yield(Marker);
    }

    impl Marker { }
}
