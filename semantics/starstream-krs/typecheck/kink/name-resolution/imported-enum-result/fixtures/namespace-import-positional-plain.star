import Definitions from "./provider.star";

fn choose() -> i64 {
    let Definitions::Positional::Item(Definitions::Point { value, flag: _ }) = Definitions::positional();
    value
}
