contract;

import { PublicKey } from starstream:std/ledger;

import { PayToPublicKey } from "./pay_to_public_key.star";

import { Nft, Collection, initialize, mint } from "./nft_minting.star";

test {
    let key = PublicKey {
        dummy: 17,
    };
    let target = PayToPublicKey::new(key);

    let collection = initialize(10);
    mint(target, collection, 2);
}
