import Definitions from "./provider.star";

struct Other { value: i64, flag: bool }

fn choose() -> i64 {
    match Definitions::produce() {
        Definitions::Point { value, flag: _ } => { value },
    }
}
