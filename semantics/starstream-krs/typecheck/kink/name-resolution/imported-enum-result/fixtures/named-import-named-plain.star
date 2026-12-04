import { named as read, Named, Point } from "./provider.star";

fn choose() -> i64 {
    let Named::Item { item: Point { value, flag: _ } } = read();
    value
}
