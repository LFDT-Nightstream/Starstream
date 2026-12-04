import { positional as read, Positional, Point } from "./provider.star";

struct Other { value: i64, flag: bool }

fn choose() -> i64 {
    let Positional::Item(Other { value, flag: _ }) = read();
    value
}
