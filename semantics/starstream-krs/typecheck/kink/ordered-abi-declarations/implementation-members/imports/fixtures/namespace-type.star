contract;
import Provider from "./provider.star";
abi Action { fn apply(value: Provider::Capability) -> Provider::Capability; }
utxo Holder {
    main fn new() { yield(Action); }
    impl Action {
        fn apply(value: Provider::Capability) -> Provider::Capability { value }
    }
}
