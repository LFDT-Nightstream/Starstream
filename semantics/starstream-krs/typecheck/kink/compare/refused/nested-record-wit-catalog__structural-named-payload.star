import { PublicKey as MatrixFlag } from starstream:std/ledger;

enum Switch { On { flag: bool }, Off }
struct Inner { value: i64 }

fn partition(input: Result<(MatrixFlag, bool), Inner>) -> i64 {
    match input {
        Result::Ok((Switch::On { flag: true }, _)) => { 1 },
        Result::Ok((Switch::On { flag: false }, _)) => { 2 },
        Result::Ok((Switch::Off, _)) => { 3 },
        Result::Err(Inner { value }) => { value },
    }
}
