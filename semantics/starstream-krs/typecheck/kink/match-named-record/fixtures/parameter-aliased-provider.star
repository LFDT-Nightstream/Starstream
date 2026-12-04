import { Point as Position } from "./provider.star";
import Definitions from "./provider.star";

struct Local { value: i64, flag: bool }

fn returns_provider() -> Definitions::Point {
    Local { flag: true, value: 11 }
}

fn returns_local() -> Local {
    Position { flag: false, value: 12 }
}

fn choose(input: Position) -> i64 {
    match input {
        Definitions::Point { value, flag: _ } => { value },
    }
}
