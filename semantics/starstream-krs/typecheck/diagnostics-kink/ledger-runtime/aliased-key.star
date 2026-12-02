import { PublicKey as Key, assert_transaction_signed_by as check_signer } from starstream:std/ledger;

script fn spend() {
    let signer = Key { dummy: 9007199254740993 };
    runtime check_signer(signer);
}
