contract;

import { Ping } from "./effects.star";

script fn effect_leaf(value: i64) -> i64 {
    raise Ping();
    value
}
