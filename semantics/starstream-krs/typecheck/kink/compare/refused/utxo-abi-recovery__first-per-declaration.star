abi First {
    fn one();
}

abi Second {
    fn two();
}

utxo FirstInvalid {
    impl First {
        fn wrong() { }
    }
    impl Second {
        fn two(value: i32) { }
    }
}

utxo LaterInvalid {
    impl Second {
        fn two() -> i32 {
            7
        }
    }
}
