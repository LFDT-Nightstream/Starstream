contract;

import { adjust as Port } from "./north.star";

script fn run(seed: i64) -> i64 {
    Port::leaf()
}
