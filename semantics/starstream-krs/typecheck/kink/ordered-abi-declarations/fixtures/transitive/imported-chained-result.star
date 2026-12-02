import { A } from "./provider.star";
fn transfer(x: Utxo, flag: bool) {
    if x is A {
        let alias = if (flag) { x } else { x };
        let next = alias.next();
        next.finish(7);
    }
}
