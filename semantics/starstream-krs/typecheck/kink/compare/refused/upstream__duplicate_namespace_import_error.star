import ns from starstream:std/cardano;
import ns from starstream:std/ledger;

fn main() -> i64 {
    runtime ns::blockHeight()
}
