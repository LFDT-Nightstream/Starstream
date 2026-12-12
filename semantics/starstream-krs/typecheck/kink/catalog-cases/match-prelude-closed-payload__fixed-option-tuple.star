import { PublicKey as OptPair } from starstream:std/ledger;

fn choose(input: OptPair) -> i64 {
    match input {
        Option::Some((Option::Some(_), _)) => { 1 },
        Option::Some((Option::None, _)) => { 2 },
        Option::None => { 0 },
    }
}
