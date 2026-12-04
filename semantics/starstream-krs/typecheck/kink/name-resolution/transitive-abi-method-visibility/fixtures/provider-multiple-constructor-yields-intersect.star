import { Step as Exposed } from "./abi.star";

utxo Counter {
    main fn new() { yield(Exposed); }
    impl Exposed {
        fn pulse(value: i64) -> i64 { value }
    }
    main fn other() { yield(); }
}
