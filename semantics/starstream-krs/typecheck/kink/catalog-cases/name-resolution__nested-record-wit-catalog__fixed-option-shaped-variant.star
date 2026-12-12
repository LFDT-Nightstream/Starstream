import { PublicKey as MatrixFlag } from starstream:std/ledger;

struct Inner { value: i64 }

fn partition(input: Result<(MatrixFlag, bool), Inner>) -> i64 {
    match input {
        Result::Ok((Option::Some(_), _)) => { 1 },
        Result::Ok((Option::None, _)) => { 2 },
        Result::Err(Inner { value }) => { value },
    }
}
