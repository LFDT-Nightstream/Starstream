import { Point as P } from "./point.star";
fn choose(choice: P) -> i64 {
    match choice {
        P { value, flag: true } => { value },
        P { flag: false, value } => { value + 1 },
    }
}
