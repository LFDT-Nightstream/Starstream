abi Advance {
    fn tick();
}

utxo Delayed {
    main fn create(x: i32) {
        yield(Advance);
        yield();
    }

    impl Advance {
        fn tick() {
            resume;
        }
    }
}
