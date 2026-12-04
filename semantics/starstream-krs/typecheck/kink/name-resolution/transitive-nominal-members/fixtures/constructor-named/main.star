contract;

import { Counter as LocalCounter } from "./provider.star";
import { Payload } from "./shape.star";

script fn run() -> i64 {
    LocalCounter::new(Payload { value: 42 }).value()
}
