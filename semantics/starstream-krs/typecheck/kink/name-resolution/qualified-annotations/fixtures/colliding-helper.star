contract;

import Shapes from "./shapes.star";
import { inspect } from "./bridge.star";

fn inspect(point: Shapes::Point) -> i64 {
    point.x
}

script fn run() -> i64 {
    0
}
