contract;
import Bridge from "./bridge.star";
import { Action } from "./bridge.star";
utxo Holder {
    main fn new() { yield(Action); }
    impl Action {
        fn apply(value: Bridge::View) -> Bridge::View { value }
    }
}
