contract;

import Port from "./leaf.star";

script fn run(seed: i64) -> i64 {
    Port(seed)
}
