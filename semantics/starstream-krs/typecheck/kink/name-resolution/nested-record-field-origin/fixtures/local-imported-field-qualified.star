import { Inner as Nick } from "./provider.star";
import Definitions from "./provider.star";

struct Other { flag: bool, value: i64 }
struct Holder { control: bool, item: Nick }
struct Outer { inner: Holder, ordinal: i64 }

fn choose(input: Outer) -> i64 {
    match input.inner.item {
        Definitions::Inner { value, flag: _ } => { value },
    }
}
