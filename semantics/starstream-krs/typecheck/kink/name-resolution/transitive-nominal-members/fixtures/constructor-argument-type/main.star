contract;

import { Counter } from "./provider.star";

script fn run() -> i64 {
    Counter::new(true).value()
}
