import { PublicKey as Wire } from starstream:std/ledger;

enum Switch { On }
enum Declared { Ready((Switch, bool)) }

fn inspect(input: Wire) -> i64 {
    let Declared::Ready((Switch::On, _)) = input;
    1
}
