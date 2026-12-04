import { Inner as Nick } from "./provider.star";
import Definitions from "./provider.star";
struct Holder { control: bool, item: Nick }

fn choose(input: Holder) -> i64 {
    match input {
        Holder { item: Definitions::Inner { value, flag: true }, control: _ } => { value },
        Holder { item: Definitions::Inner { value, flag: false }, control: _ } => { value + 1 },
    }
}
