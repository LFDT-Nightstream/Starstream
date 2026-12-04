import { Step as Exposed, Step as Alternate } from "./abi.star";

utxo Counter {
    main fn new() { if (true) { yield(Exposed); } else { yield(Alternate); } }
    impl Exposed {
        fn pulse(value: i64) -> i64 { value }
    }
}
