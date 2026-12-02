contract;
import { Events as Capability } from "./defs.star";

script fn run(u: Utxo) {
    if u is Capability {
        u.tick();
    }
}
