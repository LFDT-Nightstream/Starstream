abi Required {
    fn expected();
}

utxo Holder {
    storage {
        let mut sealed: i32;
    }

    impl Required { }
}

fn later() -> i32 {
    sealed
}
