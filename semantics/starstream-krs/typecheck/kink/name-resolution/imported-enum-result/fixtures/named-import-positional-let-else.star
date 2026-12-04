import { positional as read, Positional, Point } from "./provider.star";

fn choose() -> i64 {
    let Positional::Item(Point { value, flag: true }) = read() else { return -19; };
    value
}
