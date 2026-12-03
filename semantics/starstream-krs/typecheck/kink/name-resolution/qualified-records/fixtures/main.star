contract;

import Shapes from "./shapes.star";

script fn run() -> i64 {
    let point = Shapes::Point { w_z: 7, y: 29, x: 13 };
    point.x * 10000 + point.y * 100 + point.w_z
}
