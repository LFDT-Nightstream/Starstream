import Definitions from "./provider.star";

struct Other { value: i64, flag: bool }

fn choose() -> i64 {
    let Definitions::Named::Item { item: Other { value, flag: _ } } = Definitions::named();
    value
}
