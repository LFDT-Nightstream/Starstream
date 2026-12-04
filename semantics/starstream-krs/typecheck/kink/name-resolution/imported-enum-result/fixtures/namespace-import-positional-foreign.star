import Definitions from "./provider.star";

struct Other { value: i64, flag: bool }

fn choose() -> i64 {
    let Definitions::Positional::Item(Other { value, flag: _ }) = Definitions::positional();
    value
}
