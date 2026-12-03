contract;
import { Capability as View } from "./provider.star";
import { Capability as OtherView } from "./other.star";
abi Action { fn apply(value: View) -> View; }
utxo Holder {
    main fn new() { yield(Action); }
    impl Action {
        fn apply(value: OtherView) -> OtherView { error }
    }
}
