contract;
import { make } from "./bridge.star";
script fn run() -> i64 { make().value() }

abi Observations {
    event Value(value: i64);
}
test "Transitive nominal owner" {
    emit Value(run());
}
