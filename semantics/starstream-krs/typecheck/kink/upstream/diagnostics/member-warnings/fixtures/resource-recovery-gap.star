utxo Counter {
    storage {
        let mut counter: i64;
    }

    main fn update() {
        yield();
    }

    pub fn get() -> i64 {
        let _tmp = disclose(counter);
        missing
    }

    fn skipped() -> i64 {
        disclose(counter)
    }
}

fn after() {
    let _tmp = disclose(1);
}
