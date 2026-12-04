import { PublicKey as MatrixPair } from starstream:std/ledger;

struct Inner { value: i64 }
struct Holder { pair: MatrixPair }

fn bind(input: Holder) -> i64 {
    let Holder { pair: (Inner { value }, _) } = input;
    value
}
