contract;

import North from "./counter.star";
import South from "./south.star";

abi Observations {
    event Value(value: i64);
}

script fn run() -> i64 {
    North::Counter::new().value() + South::Counter::new().value()
}

test "Call a public method on an imported UTXO" {
    emit Value(run());
}
