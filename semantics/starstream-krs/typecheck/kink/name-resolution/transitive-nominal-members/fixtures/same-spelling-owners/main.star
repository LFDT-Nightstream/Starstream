contract;
import { make } from "./bridge.star";
utxo Counter {
    main fn new() { yield(); }
    pub fn value() -> i64 { 99 }
}
script fn run() -> i64 { make().value() + Counter::new().value() }
