contract;

import Shapes from "./shapes.star";

fn make() -> Shapes::Absent {
    Shapes::Point { x: 0, y: 0, w_z: 0 }
}

script fn run() -> i64 {
    0
}
