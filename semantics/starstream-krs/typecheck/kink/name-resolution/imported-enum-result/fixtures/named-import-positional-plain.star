import { positional as read, Positional, Point } from "./provider.star";

fn choose() -> i64 {
    let Positional::Item(Point { value, flag: _ }) = read();
    value
}
