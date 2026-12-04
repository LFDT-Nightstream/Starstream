contract;
import Provider from "./helper.star";
script fn run() -> i64 {
    let counter = Provider::Counter::kept();
    Provider::before() + Provider::after() + counter.value()
}
