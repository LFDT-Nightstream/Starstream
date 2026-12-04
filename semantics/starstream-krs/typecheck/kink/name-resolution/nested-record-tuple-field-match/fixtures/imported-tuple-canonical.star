import { Inner as Nick } from "./provider.star";
import Definitions from "./provider.star";
struct Holder { pair: (Nick, bool) }

fn choose(input: Holder) -> i64 {
    match input {
        Holder { pair: (Definitions::Inner { value: _ }, _) } => { 11 },
    }
}
