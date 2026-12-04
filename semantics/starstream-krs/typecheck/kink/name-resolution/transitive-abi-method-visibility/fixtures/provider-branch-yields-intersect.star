import { Step as Exposed } from "./abi.star";

utxo Counter {
    main fn new() { if (true) { yield(Exposed); } else { yield(); } }
    impl Exposed {
        fn pulse(value: i64) -> i64 { value }
    }
}
