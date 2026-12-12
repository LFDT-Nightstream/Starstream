import context from starstream:std;
import { blockHeight } from starstream:std/cardano;
import { PublicKey, assert_transaction_signed_by } from starstream:std/ledger;
script fn first() -> i64 { runtime blockHeight() }
script fn second() { runtime assert_transaction_signed_by(PublicKey { dummy: 17 }); }
