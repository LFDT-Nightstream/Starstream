import { Point, Point as P } from "./point.star";
fn choose(choice: Point) -> i64 {
    match choice {
        Point { flag: _, value } => { value },
        P { flag: _, value } => { value + 1 },
        _ => { 9 },
    }
}
