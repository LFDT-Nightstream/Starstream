contract;

import { PublicKey, assert_transaction_signed_by } from starstream:std/ledger;

abi IPayToPublicKey {
    fn consume();
}

utxo PayToPublicKey {
    storage {
        let mut _recipient: PublicKey;
    }

    main fn start(pub recipient: PublicKey) {
        _recipient = recipient;
        yield(IPayToPublicKey);
    }

    impl IPayToPublicKey {
        fn consume() {
            runtime assert_transaction_signed_by(_recipient);
            resume;
        }
    }
}

script fn create() {
    let output = PayToPublicKey::start(PublicKey { dummy: 17 });
}

script fn spend(input: PayToPublicKey) {
    input.consume();
}
