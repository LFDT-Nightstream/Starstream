utxo Counter {
    storage {
        let mut counter: i64;
    }

    main fn update(nextCounter: i64) {

        counter = nextCounter;
    }
}

fn after() {
    let _tmp = disclose(1);
}
