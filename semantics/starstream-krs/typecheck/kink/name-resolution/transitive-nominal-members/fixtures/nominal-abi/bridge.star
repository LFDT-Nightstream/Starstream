import { Capability, take } from "./provider.star";
fn view(x: Utxo) -> Capability { take(x) }
