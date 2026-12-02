contract;
import Provider from "./provider.star";

fn inspect(value: Capability) -> i64 {
    return value.get();
}

script fn run() {}
