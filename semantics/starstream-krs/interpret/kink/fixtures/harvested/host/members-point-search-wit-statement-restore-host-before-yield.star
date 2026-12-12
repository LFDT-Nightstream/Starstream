import { blockHeight as height } from starstream:std/cardano;

utxo Holder {
    storage {
        let mut count: i64;
    }

    main fn open() {
        let current = runtime height();
        yield();
        count = disclose(current);
        yield();
    }

    pub fn read() -> i64 {
        count
    }

    pub fn step() {
        resume;
    }
}
