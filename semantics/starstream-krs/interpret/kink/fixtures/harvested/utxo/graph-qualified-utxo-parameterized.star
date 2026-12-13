contract;

import Resources from "./counter.star";

abi Observations {
    event Value(value: i64);
}

script fn run() -> i64 {
    Resources::Counter::new(7).value(2)
}

test "Call a public method on an imported UTXO" {
    emit Value(run());
}
