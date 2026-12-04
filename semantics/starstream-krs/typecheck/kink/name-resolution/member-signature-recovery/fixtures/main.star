contract;
import { Counter, before, after } from "./helper.star";
script fn run() -> i64 {
    let counter = Counter::kept();
    before() + after() + counter.value()
}
