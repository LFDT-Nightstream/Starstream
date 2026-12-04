import { PublicKey as MatrixPair } from starstream:std/ledger;

struct Inner { value: i64 }
struct Holder { pair: MatrixPair }

fn inspect(input: Holder) -> i64 {
    match input {
        Holder { pair: (Inner { value: value }, _) } => { value },
    }
}
