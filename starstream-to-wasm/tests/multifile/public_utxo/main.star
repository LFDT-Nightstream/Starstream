contract;

import { Coin, Counter } from "./counter.star";

abi Observations {
    event Value(pub value: i64);
}

script fn run() -> i64 {
    Counter::new().value()
}

test "Call a public method on an imported UTXO" {
    emit Value(run());
}

script fn run_token() -> i64 {
    Coin::mint(7).value()
}

test "Call a public method on an imported token" {
    emit Value(run_token());
}
