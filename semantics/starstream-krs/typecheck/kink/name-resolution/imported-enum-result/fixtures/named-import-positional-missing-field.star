import { positional as read, Positional, Point } from "./provider.star";

fn choose() -> i64 {
    let Positional::Item(Point { value }) = read() else { return -19; };
    value
}
