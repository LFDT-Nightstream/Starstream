import Shapes from "./shapes.star";

fn inspect(point: Shapes::Point) -> i64 {
    point.x * 10000 + point.y * 100 + point.w_z
}
