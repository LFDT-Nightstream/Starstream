import { Point } from "./point.star";
fn choose(choice: Point) -> i64 {
    match choice {
        Point { value, flag: true } => { value },
        Point { flag: false, value } => { value + 1 },
    }
}
