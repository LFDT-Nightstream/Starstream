import { Point as Position } from "./provider.star";
import Definitions from "./provider.star";

struct Local { value: i64, flag: bool }

fn returns_provider() -> Definitions::Point {
    Local { flag: true, value: 11 }
}

fn returns_local() -> Local {
    Position { flag: false, value: 12 }
}

fn choose() -> i64 {
    let input: Local = Position { flag: true, value: 7 };
    match input {
        Definitions::Point { value, flag: _ } => { value },
    }
}
