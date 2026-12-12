import { PublicKey as MatrixFlag } from starstream:std/ledger;

struct Inner { value: i64 }

fn partition(input: MatrixFlag) -> i64 {
    match input {
        Result::Ok(Inner { value }) => { value },
        Result::Err(_) => { 0 },
    }
}
