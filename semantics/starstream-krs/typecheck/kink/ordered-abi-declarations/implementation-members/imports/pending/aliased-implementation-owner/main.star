contract;
import { Capability as View } from "./provider.star";
import { Action as Local } from "./bridge.star";
utxo Holder {
    main fn new() { yield(Local); }
    impl Local {
        fn apply(value: View) -> View { value }
    }
}
