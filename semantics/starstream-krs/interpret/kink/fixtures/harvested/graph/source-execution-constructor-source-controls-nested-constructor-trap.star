abi Logs {
    event Started();
}

utxo Pending {
    main fn create() {
        emit Started();
        error;
    }
}

test "Construction propagates the trap" {
    let _pending = Pending::create();
}
