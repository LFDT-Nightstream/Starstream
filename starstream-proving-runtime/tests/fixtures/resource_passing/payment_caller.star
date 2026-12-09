contract;

import { send_single_token } from "../../../../examples/pay_to_public_key.star";
import { hand_back } from "./hand_back.star";
import { PublicKey } from starstream:std/ledger;

token PaymentToken {
    storage {
        let mut attachments: u64;
    }

    mint fn issue() {
        attachments = 0;
    }

    impl Token {
        fn attach(to: Utxo) {
            attachments = attachments + 1;
        }
        fn detach(source: Utxo) {}
    }
}

script fn payment_caller() {
    let token: Token = PaymentToken::issue();
    send_single_token(PublicKey { dummy: 17 }, token);
}

script fn reuse_after_move() {
    let token: Token = PaymentToken::issue();
    send_single_token(PublicKey { dummy: 17 }, token);
    let other: Token = PaymentToken::issue();
    send_single_token(PublicKey { dummy: 18 }, other);
}

script fn round_trip() {
    let token: Token = PaymentToken::issue();
    let returned: Token = hand_back(token);
    send_single_token(PublicKey { dummy: 19 }, returned);
}
