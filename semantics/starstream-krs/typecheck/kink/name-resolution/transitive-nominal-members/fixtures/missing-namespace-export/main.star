contract;
import Bridge from "./bridge.star";
script fn run() -> i64 { Bridge::Counter::new().value() }
