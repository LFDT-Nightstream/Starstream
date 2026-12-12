import { PublicKey as MatrixPair } from starstream:std/ledger;

struct Inner { value: i64 }

fn bind(input: MatrixPair) -> i64 {
    let (item, _) = input;
    let Inner { value } = item;
    value
}
