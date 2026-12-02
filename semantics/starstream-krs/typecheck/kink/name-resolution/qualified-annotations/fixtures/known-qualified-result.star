contract;

import Shapes from "./shapes.star";

fn make() -> Shapes::Point {
    Shapes::Point { x: 13, y: 29, w_z: 7 }
}

script fn run() -> i64 {
    let point = make();
    point.y
}
