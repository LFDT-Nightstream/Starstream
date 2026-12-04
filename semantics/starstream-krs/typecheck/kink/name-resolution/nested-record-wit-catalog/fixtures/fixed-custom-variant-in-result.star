import { PublicKey as MatrixFlag } from starstream:std/ledger;

enum Switch { On, Off }
struct Inner { value: i64 }

fn partition(input: Result<(MatrixFlag, bool), Inner>) -> i64 {
    match input {
        Result::Ok((Switch::On, _)) => { 1 },
        Result::Ok((Switch::Off, _)) => { 2 },
        Result::Err(Inner { value }) => { value },
    }
}
