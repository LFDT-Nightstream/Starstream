abi Effects {
    effect Ask();
}

utxo Meter {
    main fn open() {
        try {
            raise Ask();
        } with Ask() {
            yield();
        }
    }
}
