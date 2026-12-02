contract;
import { Capability as Selected } from "./provider.star";
fn inspect(value: Selected) -> i64 { return value.get(); }
fn narrow(value: Utxo) -> Selected { if value is Selected { value } else { error } }
script fn run() {}
