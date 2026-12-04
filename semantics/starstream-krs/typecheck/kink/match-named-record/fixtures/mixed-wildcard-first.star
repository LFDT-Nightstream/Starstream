import { Point, Point as P } from "./point.star";
fn choose(choice: Point) -> i64 {
    match choice {
        _ => { 9 },
        P { flag: _, value } => { value + 1 },
    }
}
