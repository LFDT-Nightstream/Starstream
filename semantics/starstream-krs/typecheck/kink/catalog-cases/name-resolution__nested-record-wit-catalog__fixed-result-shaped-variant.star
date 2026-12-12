import { PublicKey as MatrixFlag } from starstream:std/ledger;

struct Inner { value: i64 }
enum Outer { Case(MatrixFlag), Error(Inner) }

fn partition(input: Outer) -> i64 {
    match input {
        Outer::Case(Result::Ok(_)) => { 1 },
        Outer::Case(Result::Err(_)) => { 2 },
        Outer::Error(Inner { value }) => { value },
    }
}
