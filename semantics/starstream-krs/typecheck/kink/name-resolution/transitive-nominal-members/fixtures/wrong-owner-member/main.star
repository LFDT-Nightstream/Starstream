contract;
import { make } from "./bridge.star";
utxo Counter {
    main fn new() { yield(); }
    pub fn other() -> i64 { 99 }
}
script fn run() -> i64 { make().other() }
