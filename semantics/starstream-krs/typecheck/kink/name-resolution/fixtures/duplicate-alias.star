contract;

import { first as selected } from "./a.star";
import { second as selected } from "./b.star";

script fn run(seed: i64) -> i64 {
    selected(seed)
}
