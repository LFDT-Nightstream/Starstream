import { Point as Position } from "./provider.star";
import Definitions from "./provider.star";

struct Local { value: i64, flag: bool }

fn returns_provider() -> Definitions::Point {
    Local { flag: true, value: 11 }
}

fn returns_local() -> Local {
    Position { flag: false, value: 12 }
}

fn choose(choice: bool) -> i64 {
    let input = if (choice) { Local { flag: true, value: 13 } } else { Position { flag: false, value: 14 } };
    match input {
        Definitions::Point { value, flag: _ } => { value },
    }
}
