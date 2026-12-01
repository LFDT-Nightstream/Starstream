abi Notify {
    fn listen();
}

utxo Ready {
    impl Notify {
        fn listen() { }
    }
}

utxo Wrong {
    impl Notify {
        fn listen(value: i32) { }
    }
}

utxo AlsoReady {
    impl Notify {
        fn listen() { }
    }
}
