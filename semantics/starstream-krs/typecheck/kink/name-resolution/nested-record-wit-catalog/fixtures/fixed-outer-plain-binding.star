import { PublicKey as MatrixFlag } from starstream:std/ledger;

struct Inner { value: i64 }

fn extract(input: MatrixFlag) -> i64 {
    let Option::Some(Inner { value }) = input;
    value
}
