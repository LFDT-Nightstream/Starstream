contract;

import library from "./provider.star";
import { Payload } from "./shape.star";

script fn run() -> i64 {
    library::Counter::new(Payload { value: 42 }).value()
}
