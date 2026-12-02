contract;

import North from "./north.star";
import South from "./south.star";

script fn run(seed: i64) -> i64 {
    let left = North::adjust(seed);
    let right = South::adjust(seed);
    left * 100 + right + South::base()
}
