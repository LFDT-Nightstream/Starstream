import { PublicKey as MatrixFlag } from starstream:std/ledger;

struct Inner { value: i64 }

fn partition(input: MatrixFlag) -> i64 {
    match input {
        Option::Some(Inner { value }) => { value },
        Option::None => { 0 },
    }
}
