import { assert_transaction_signed_by as assert_signer } from starstream:std/ledger;

script fn spend() {
    runtime assert_signer(false);
}
