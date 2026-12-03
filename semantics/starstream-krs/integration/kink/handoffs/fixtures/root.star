contract;

import { next } from "./helper.star";
import { work } from "./callee.star";

abi CounterApi {
    fn add(amount: i64);
    fn retire();
    event Updated(amount: i64);
}

utxo Counter {
    storage {
        let mut count: i64;
    }

    main fn new(pub initial: i64) {
        count = initial;
        yield(CounterApi);
    }

    impl CounterApi {
        fn add(pub amount: i64) {
            count = count + amount;
        }

        fn retire() {
            resume;
        }
    }
}

script fn setup(initial: i64) {
    let counter = Counter::new(initial);
}

script fn run(seed: i64, a: Counter, b: Counter) {
    let first = work(next(seed)) + 1;
    if (seed == 8) {
        b.add(first);
    } else {
        a.add(first);
    }
    emit Updated(disclose(first));
    let second = if (seed == 10) { -1 } else { next(seed) + 1 };
    let last = work(second);
    if (seed == 8) {
        b.add(last);
        a.retire();
    } else {
        a.add(last);
        b.retire();
    }
}
