import Definitions from "./provider.star";

fn choose() -> i64 {
    let Definitions::Named::Item { item: Definitions::Point { value } } = Definitions::named() else { return -19; };
    value
}
