import { Point, Point as P } from "./point.star";
fn choose(choice: Point) -> i64 {
    match choice {
        P { flag: _, value } => { value + 1 },
        Point { flag: _, value } => { value },
    }
}
