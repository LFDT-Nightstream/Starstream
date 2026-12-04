import { Payload } from "./shape.star";

utxo Counter {
    storage {
        let mut stored: i64;
    }

    main fn new(pub input: Payload) {
        stored = input.value;
        yield();
    }

    pub fn value() -> i64 {
        stored
    }
}
