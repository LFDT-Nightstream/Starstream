contract;

import Port from "./leaf.star";
import { adjust as Port } from "./north.star";

script fn run(seed: i64) -> i64 {
    Port(seed) + Port::leaf()
}
