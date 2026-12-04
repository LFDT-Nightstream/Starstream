import { Inner, plain } from "./provider.star";

fn choose(input: Inner) -> i64 {
    let Inner { value } = plain(input);
    value
}
