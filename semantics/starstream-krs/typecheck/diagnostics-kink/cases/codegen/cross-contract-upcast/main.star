contract;

import Provider from "./provider.star";

fn consume(target: Utxo) {}

fn coerce_holder(holder: Provider::Holder) {
    consume(holder);
}
