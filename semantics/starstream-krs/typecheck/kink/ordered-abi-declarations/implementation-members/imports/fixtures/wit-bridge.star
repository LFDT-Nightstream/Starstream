import { Capability as View } from "./provider.star";
import { PublicKey as Key } from starstream:std/ledger;
abi Action { fn apply(value: View, key: Key) -> View; }
