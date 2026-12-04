import { produce as read, Point } from "./provider.star";

struct Other { value: i64, flag: bool }

fn choose() -> i64 {
    match read() {
        Point { value, flag: _ } => { value },
    }
}
