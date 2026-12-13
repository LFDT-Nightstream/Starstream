import { PublicKey as MatrixFlag } from starstream:std/ledger;

struct Inner { value: i64 }

fn partition(input: Result<MatrixFlag, Inner>) -> i64 {
    match input {
        Result::Ok(Option::Some(true)) => { 1 },
        Result::Ok(Option::Some(false)) => { 2 },
        Result::Ok(Option::None) => { 3 },
        Result::Err(Inner { value }) => { value },
    }
}
