contract;
import { PublicKey as LocalKey } from starstream:std/ledger;
import Provider from "./provider.star";
import { Action } from "./bridge.star";
utxo Holder {
    main fn new() { yield(Action); }
    impl Action {
        fn apply(value: Provider::Capability, key: LocalKey) -> Provider::Capability { value }
    }
}
