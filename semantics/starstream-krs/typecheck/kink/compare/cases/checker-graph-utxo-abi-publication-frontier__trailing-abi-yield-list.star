abi Left {
    fn value();
}

abi Right {
    fn value();
}

utxo M {
    main fn new() {
        yield(Left, Right,);
    }

    pub fn reset() {}

    impl Left {
        fn value() {}
    }

    impl Right {
        fn value() {}
    }
}
