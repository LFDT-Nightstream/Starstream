contract;

import { first as selected } from "./a.star";

script fn run(seed: i64, choose: bool) -> i64 {
    let first = selected(seed);
    let mut shadowed = seed;
    if (choose) {
        let seed = selected(seed + 1);
        shadowed = seed;
    }
    first + shadowed + seed
}
