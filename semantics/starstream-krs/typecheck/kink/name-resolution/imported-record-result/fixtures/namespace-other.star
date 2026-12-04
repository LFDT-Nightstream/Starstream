import Definitions from "./provider.star";

struct Other { value: i64, flag: bool }

fn choose() -> i64 {
    match Definitions::produce() {
        Other { value, flag: _ } => { value },
    }
}
