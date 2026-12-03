contract;
import Provider from "./provider.star";

abi Capability {
    fn local_read() -> i64;
}

fn from_provider(value: Provider::Capability) -> i64 {
    return value.get();
}

fn from_local(value: Capability) -> i64 {
    return value.local_read();
}

script fn run() {}
