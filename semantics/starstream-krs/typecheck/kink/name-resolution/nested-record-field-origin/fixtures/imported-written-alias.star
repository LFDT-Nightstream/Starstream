import { Outer as Subject, Inner as Nick } from "./provider.star";
import Definitions from "./provider.star";

struct Other { flag: bool, value: i64 }

fn choose(input: Subject) -> i64 {
    match input.inner.item {
        Nick { value, flag: _ } => { value },
    }
}
