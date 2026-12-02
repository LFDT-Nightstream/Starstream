contract;

import Shapes from "./shapes.star";
import Bridge from "./bridge.star";

script fn run(seed: i64) -> i64 {
    let point: Shapes::Point = Shapes::Point { w_z: 7, y: 29, x: seed };
    Bridge::inspect(point)
}
