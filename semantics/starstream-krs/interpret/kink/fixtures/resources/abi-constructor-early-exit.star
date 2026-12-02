abi Signal {
    fn ring();
}

utxo Doorbell {
    main fn open(enabled: i32) {
        if (enabled == 0) {
            return;
        } else {
            yield(Signal);
        }
    }

    impl Signal {
        fn ring() {
            resume;
        }
    }
}
