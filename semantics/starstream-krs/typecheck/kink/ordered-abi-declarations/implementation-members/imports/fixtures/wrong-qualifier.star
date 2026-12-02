contract;
import { Capability as View } from "./provider.star";
abi Action { fn apply(value: View) -> View; }
utxo Holder {
    main fn new() { yield(Action); }
    impl Action {
        fn apply(value: Absent::Capability) -> View { value }
    }
}
