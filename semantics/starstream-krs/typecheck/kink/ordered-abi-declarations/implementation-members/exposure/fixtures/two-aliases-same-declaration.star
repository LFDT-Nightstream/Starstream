contract;
import { Capability as View } from "./provider.star";
import { Action as Local, Action as Exposed } from "./bridge.star";
utxo Holder {
    main fn new() { yield(Exposed); }
    impl Local {
        fn apply(value: View) -> View { value }
    }
}
