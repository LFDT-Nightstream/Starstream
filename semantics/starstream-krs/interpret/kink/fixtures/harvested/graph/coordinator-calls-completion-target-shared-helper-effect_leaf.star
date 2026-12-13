contract;

import { ping } from "./effects.star";

script fn effect_leaf(value: i64) -> i64 {
    ping();
    value
}
