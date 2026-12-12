utxo Child {
    main fn create() {
        return;
    }
}

utxo Holder {
    storage {
        let mut count: i64;
    }

    main fn open(with_child: bool) {
        count = 1;
        if (with_child) {
            let child = Child::create();
            count = 7;
        } else {
            count = 2;
        }
        yield();
        count = count + 1;
        yield();
    }

    pub fn read() -> i64 {
        count
    }

    pub fn step() {
        resume;
    }
}
