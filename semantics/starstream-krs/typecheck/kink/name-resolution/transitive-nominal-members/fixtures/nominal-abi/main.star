import { view } from "./bridge.star";
fn invoke(x: Utxo) -> i64 { view(x).value() }
