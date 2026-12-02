contract;
import { Capability as View } from "./provider.star";
import { Action } from "./bridge.star";
utxo Holder {
    main fn new() { yield(Action); }
    impl Action {
        fn apply(value: View) -> View { value }
    }
}
