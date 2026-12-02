contract;
import { make } from "./bridge.star";
script fn run() -> i64 { Counter::new().value() }
